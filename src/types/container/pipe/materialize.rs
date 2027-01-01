//! Deterministic typed-tree materialization for local `'view'` streams in `graph_store`.
//!
//! Implements the 4 mechanical flattening / hydration rules (zero schema-guessing):
//! 1. Assoc with `[type "<NodeType>"]` -> Node (`id` = explicit `[id "..."]` or structural path).
//! 2. Key whose value is a typed node, keyed map of typed nodes/refs, or list of typed nodes/refs
//!    -> Edge(s) `(parent) -[:<key>]-> (child)`.
//! 3. Key whose value is `[ref "<target_id>"]` (or `[ref "<target_id>" [[...props...]]]`)
//!    -> Edge only `(parent) -[:<key>]-> (<target_id>)` (never asserts or tombstones target).
//! 4. Everything else inside a typed node -> inline JSON properties on that node.

use super::db::{
    assoc_get_str, db_err, item_to_json, json_to_item, key_item_to_string, notify_local_stream,
    now_unix, resolve_db_path, store_err, with_store,
};
use crate::axiom::{self, eval_with_limit, get_error};
use crate::derivation::{Fit, TryDerive, TryFit};
use crate::list;
use crate::serialize;
use crate::types::container::{
    self as coll, assoc,
    dictionary::Dictionary,
    environment::Environment,
    stack::Stack,
    Mutey,
};
use crate::types::{Error, Item, Sometime, Word, WordData};
use graph_store::{
    default_edge_id, DesiredEdge, DesiredNode, EdgeRecord, EntityTreeSnapshot, GraphStore,
    NodeRecord, ViewDiffStats,
};
use internment::Intern;
use once_cell::sync::Lazy;
use serde_json::{Map, Value};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;

pub const DEFAULT_SNIPPET_MAX_STEPS: usize = 10_000;
pub const DEFAULT_SNIPPET_MAX_NODES: usize = 1_024;

/// Impure words stripped from the sandboxed `functional` dictionary used to execute
/// untrusted materializer snippets. Mirrors `dictionary.kcats` (`functional`) plus
/// the `graph-view-*` builtins.
const SANDBOX_REVOKED_WORDS: &[&str] = &[
    "aead-seal",
    "animate",
    "attend",
    "blob-file",
    "blob-get",
    "blob-info",
    "blob-put",
    "blob-share",
    "blob-slice",
    "blob-sync",
    "cache",
    "cursor",
    "cypher",
    "cypher-write",
    "decache",
    "default-peer",
    "dht-get",
    "dht-put",
    "file-in",
    "file-out",
    "graph-activate",
    "graph-edge",
    "graph-frontier",
    "graph-fts",
    "graph-node",
    "graph-query",
    "graph-stream",
    "graph-tombstone",
    "graph-view-apply",
    "graph-view-ensure",
    "graph-view-step",
    "graph-watch",
    "halt",
    "handoff",
    "identity-status",
    "peer-connect",
    "peer-demand",
    "peer-peers",
    "peer-relay",
    "peer-start",
    "peer-stop",
    "pipe-info",
    "platform",
    "random",
    "receiver",
    "root-assign",
    "root-create",
    "root-revoke",
    "root-revoke-self",
    "sender",
    "serversocket",
    "socket",
    "standard",
    "stream-chunk",
    "stream-create",
    "stream-follow",
    "stream-freeze",
    "stream-info",
    "stream-ingest",
    "stream-open",
    "stream-seal",
    "stream-share",
    "stream-sync",
    "stream-unfollow",
    "stream-unlock",
    "timer",
    "timestamps",
];

static FUNCTIONAL_SNIPPET_DICT: Lazy<Dictionary> = Lazy::new(|| {
    if crate::config::PlatformConfig::get().is_err() {
        crate::config::configure_platform();
    }
    let mut dict = Environment::default().dictionary.clone();
    let revoked: HashSet<&str> = SANDBOX_REVOKED_WORDS.iter().copied().collect();
    let keys_to_remove: Vec<Word> = dict
        .words
        .keys()
        .filter(|w| revoked.contains(w.data.as_str()))
        .copied()
        .collect();
    let words_mut = dict.words.mutate();
    for k in keys_to_remove {
        words_mut.remove(&k);
    }
    dict.resolve();
    dict
});

fn make_word(name: &str) -> Word {
    Word::new(WordData {
        data: Intern::new(name.to_string()),
        quoted: false,
        namespace: None,
    })
}

fn key_from_str(k: &str) -> assoc::KeyItem {
    assoc::KeyItem::try_derive(k).unwrap_or_else(|_| assoc::KeyItem::String(k.to_string()))
}

/// Parses `[ref "<target_id>"]` or `[ref "<target_id>" [[...edge_props...]]]`.
fn parse_ref_item(item: &Item) -> Result<Option<(String, Map<String, Value>)>, Error> {
    let Item::List(list) = item else {
        return Ok(None);
    };
    if list.len() < 2 || list.len() > 3 {
        return Ok(None);
    }
    let Some(first) = list.get(0) else {
        return Ok(None);
    };
    let is_ref_word = match first {
        Item::Word(w) => w.data.as_str() == "ref",
        _ => false,
    };
    if !is_ref_word {
        return Ok(None);
    }
    let target: String = list
        .get(1)
        .ok_or_else(|| db_err("ref requires a target id string"))?
        .clone()
        .try_fit()?;
    if target.is_empty() {
        return Err(db_err("ref target id must be non-empty"));
    }
    let props = if let Some(p_item) = list.get(2) {
        let a = assoc::Associative::try_derive(p_item.clone())?;
        let mut m = Map::new();
        for (k, v) in a.into_iter() {
            m.insert(key_item_to_string(&k)?, item_to_json(&v)?);
        }
        m
    } else {
        Map::new()
    };
    Ok(Some((target, props)))
}

/// Returns `true` if `item` is an associative container carrying a non-empty string `type` key.
fn is_typed_node(item: &Item) -> bool {
    let Ok(a) = assoc::Associative::try_derive(item.clone()) else {
        return false;
    };
    matches!(assoc_get_str(&a, "type"), Ok(Some(t)) if !t.is_empty())
}

/// Returns `true` if `item` is a non-empty associative container WITHOUT `type` where every value
/// is either a typed node or a `[ref ...]`.
fn is_keyed_map_of_typed_or_refs(item: &Item) -> Result<bool, Error> {
    if is_typed_node(item) {
        return Ok(false);
    }
    let Ok(a) = assoc::Associative::try_derive(item.clone()) else {
        return Ok(false);
    };
    let entries: Vec<(assoc::KeyItem, Item)> = a.into_iter().collect();
    if entries.is_empty() {
        return Ok(false);
    }
    for (_, v) in &entries {
        if !is_typed_node(v) && parse_ref_item(v)?.is_none() {
            return Ok(false);
        }
    }
    Ok(true)
}

/// Returns `true` if `item` is a non-empty `List` (not a `[ref ...]` itself, not an assoc)
/// where every element is a typed node or a `[ref ...]`.
fn is_list_of_typed_or_refs(item: &Item) -> Result<bool, Error> {
    let Item::List(list) = item else {
        return Ok(false);
    };
    if list.is_empty() || parse_ref_item(item)?.is_some() {
        return Ok(false);
    }
    for elem in list.iter() {
        if !is_typed_node(elem) && parse_ref_item(elem)?.is_none() {
            return Ok(false);
        }
    }
    Ok(true)
}

fn explicit_node_id(item: &Item) -> Result<Option<String>, Error> {
    let a = assoc::Associative::try_derive(item.clone())?;
    Ok(assoc_get_str(&a, "id")?.filter(|s| !s.is_empty()))
}

fn flatten_node_rec(
    node_id: &str,
    item: &Item,
    out_nodes: &mut Vec<DesiredNode>,
    out_edges: &mut Vec<DesiredEdge>,
    max_nodes: usize,
) -> Result<(), Error> {
    if out_nodes.len() >= max_nodes {
        return Err(db_err(format!(
            "materialization exceeded max node budget ({max_nodes})"
        )));
    }
    let a = assoc::Associative::try_derive(item.clone()).map_err(|_| {
        db_err(format!(
            "materialized node '{node_id}' must be an association with a [type \"...\"] key"
        ))
    })?;
    let node_type = assoc_get_str(&a, "type")?
        .filter(|s| !s.is_empty())
        .ok_or_else(|| {
            db_err(format!(
                "materialized node '{node_id}' is missing required [type \"...\"]"
            ))
        })?;
    let name = assoc_get_str(&a, "name")?.unwrap_or_default();
    let mut props_map = Map::new();

    // Sort keys deterministically so output order is stable.
    let mut entries: Vec<(String, Item)> = Vec::new();
    for (k, v) in a.into_iter() {
        let ks = key_item_to_string(&k)?;
        if matches!(ks.as_str(), "type" | "name" | "id") {
            continue;
        }
        entries.push((ks, v));
    }
    entries.sort_by(|a, b| a.0.cmp(&b.0));

    for (key_str, v) in entries {
        if let Some((ref_target, edge_props)) = parse_ref_item(&v)? {
            out_edges.push(DesiredEdge {
                edge_id: default_edge_id(node_id, &key_str, &ref_target),
                source_id: node_id.to_string(),
                relation: key_str,
                target_id: ref_target,
                properties: Value::Object(edge_props),
            });
        } else if is_typed_node(&v) {
            let child_id =
                explicit_node_id(&v)?.unwrap_or_else(|| format!("{node_id}/{key_str}"));
            out_edges.push(DesiredEdge {
                edge_id: default_edge_id(node_id, &key_str, &child_id),
                source_id: node_id.to_string(),
                relation: key_str,
                target_id: child_id.clone(),
                properties: Value::Object(Map::new()),
            });
            flatten_node_rec(&child_id, &v, out_nodes, out_edges, max_nodes)?;
        } else if is_keyed_map_of_typed_or_refs(&v)? {
            let sub_assoc = assoc::Associative::try_derive(v)?;
            let mut sub_entries: Vec<(String, Item)> = Vec::new();
            for (sk, sv) in sub_assoc.into_iter() {
                sub_entries.push((key_item_to_string(&sk)?, sv));
            }
            sub_entries.sort_by(|a, b| a.0.cmp(&b.0));
            for (sub_key, sub_v) in sub_entries {
                if let Some((ref_target, mut edge_props)) = parse_ref_item(&sub_v)? {
                    edge_props.insert("_key".to_string(), Value::String(sub_key.clone()));
                    out_edges.push(DesiredEdge {
                        edge_id: format!("{node_id}:{key_str}:{sub_key}:{ref_target}"),
                        source_id: node_id.to_string(),
                        relation: key_str.clone(),
                        target_id: ref_target,
                        properties: Value::Object(edge_props),
                    });
                } else {
                    let child_id = explicit_node_id(&sub_v)?
                        .unwrap_or_else(|| format!("{node_id}/{key_str}/{sub_key}"));
                    let mut edge_props = Map::new();
                    edge_props.insert("_key".to_string(), Value::String(sub_key));
                    out_edges.push(DesiredEdge {
                        edge_id: default_edge_id(node_id, &key_str, &child_id),
                        source_id: node_id.to_string(),
                        relation: key_str.clone(),
                        target_id: child_id.clone(),
                        properties: Value::Object(edge_props),
                    });
                    flatten_node_rec(&child_id, &sub_v, out_nodes, out_edges, max_nodes)?;
                }
            }
        } else if is_list_of_typed_or_refs(&v)? {
            let Item::List(list) = v else {
                unreachable!();
            };
            for (idx, elem) in list.iter().enumerate() {
                if let Some((ref_target, mut edge_props)) = parse_ref_item(elem)? {
                    edge_props.insert("_idx".to_string(), Value::Number((idx as i64).into()));
                    out_edges.push(DesiredEdge {
                        edge_id: format!("{node_id}:{key_str}:{idx}:{ref_target}"),
                        source_id: node_id.to_string(),
                        relation: key_str.clone(),
                        target_id: ref_target,
                        properties: Value::Object(edge_props),
                    });
                } else {
                    let child_id = explicit_node_id(elem)?
                        .unwrap_or_else(|| format!("{node_id}/{key_str}/{idx}"));
                    let mut edge_props = Map::new();
                    edge_props.insert("_idx".to_string(), Value::Number((idx as i64).into()));
                    out_edges.push(DesiredEdge {
                        edge_id: default_edge_id(node_id, &key_str, &child_id),
                        source_id: node_id.to_string(),
                        relation: key_str.clone(),
                        target_id: child_id.clone(),
                        properties: Value::Object(edge_props),
                    });
                    flatten_node_rec(&child_id, elem, out_nodes, out_edges, max_nodes)?;
                }
            }
        } else {
            props_map.insert(key_str, item_to_json(&v)?);
        }
    }

    out_nodes.push(DesiredNode {
        id: node_id.to_string(),
        node_type,
        name,
        properties: Value::Object(props_map),
    });
    Ok(())
}

/// Flattens a typed `kcats` association tree into `(Vec<DesiredNode>, Vec<DesiredEdge>)`
/// rooted at `target_id` using the 4 mechanical rules.
pub fn flatten_typed_item(
    target_id: &str,
    item: &Item,
    max_nodes: usize,
) -> Result<(Vec<DesiredNode>, Vec<DesiredEdge>), Error> {
    let mut nodes = Vec::new();
    let mut edges = Vec::new();
    flatten_node_rec(target_id, item, &mut nodes, &mut edges, max_nodes)?;
    Ok((nodes, edges))
}

fn build_ref_item(target_id: &str, edge_props: &Map<String, Value>) -> Result<Item, Error> {
    let mut cleaned = Map::new();
    for (k, v) in edge_props {
        if k == "_key" || k == "_idx" {
            continue;
        }
        cleaned.insert(k.clone(), v.clone());
    }
    let mut l = coll::List::new();
    l.push_back(Item::Word(make_word("ref")));
    l.push_back(target_id.to_string().fit());
    if !cleaned.is_empty() {
        let mut a = assoc::AssociationContent::new();
        for (k, v) in cleaned {
            a.insert(key_from_str(&k), json_to_item(&v)?);
        }
        l.push_back(Arc::new(a).fit());
    }
    Ok(l.fit())
}

fn hydrate_node_rec(
    node_id: &str,
    node_map: &HashMap<&str, &NodeRecord>,
    edges_by_src: &HashMap<&str, BTreeMap<&str, Vec<&EdgeRecord>>>,
    visited: &mut std::collections::HashSet<String>,
) -> Result<Item, Error> {
    let rec = node_map
        .get(node_id)
        .ok_or_else(|| db_err(format!("missing node '{node_id}' in entity snapshot")))?;
    let mut a = assoc::AssociationContent::new();
    a.insert(key_from_str("type"), rec.node_type.clone().fit());
    if !rec.name.is_empty() {
        a.insert(key_from_str("name"), rec.name.clone().fit());
    }
    if let Ok(Value::Object(props)) = serde_json::from_str::<Value>(&rec.properties) {
        for (k, v) in props {
            a.insert(key_from_str(&k), json_to_item(&v)?);
        }
    }

    if let Some(rel_map) = edges_by_src.get(node_id) {
        for (&rel, rel_edges) in rel_map {
            let parsed_edges: Vec<(&EdgeRecord, Map<String, Value>)> = rel_edges
                .iter()
                .map(|e| {
                    let m = serde_json::from_str::<Value>(&e.properties)
                        .ok()
                        .and_then(|v| v.as_object().cloned())
                        .unwrap_or_default();
                    (*e, m)
                })
                .collect();

            let all_keyed = parsed_edges
                .iter()
                .all(|(_, m)| m.get("_key").and_then(|v| v.as_str()).is_some());
            let all_indexed = parsed_edges
                .iter()
                .all(|(_, m)| m.get("_idx").and_then(|v| v.as_i64()).is_some());

            let val_item = if all_keyed {
                let mut sub = assoc::AssociationContent::new();
                for (edge, props) in parsed_edges {
                    let k = props.get("_key").and_then(|v| v.as_str()).unwrap();
                    let child_val = if node_map.contains_key(edge.target_id.as_str())
                        && visited.insert(edge.target_id.clone())
                    {
                        hydrate_node_rec(&edge.target_id, node_map, edges_by_src, visited)?
                    } else {
                        build_ref_item(&edge.target_id, &props)?
                    };
                    sub.insert(key_from_str(k), child_val);
                }
                Arc::new(sub).fit()
            } else if all_indexed {
                let mut indexed = parsed_edges;
                indexed.sort_by_key(|(_, m)| m.get("_idx").and_then(|v| v.as_i64()).unwrap_or(0));
                let mut list = coll::List::new();
                for (edge, props) in indexed {
                    let child_val = if node_map.contains_key(edge.target_id.as_str())
                        && visited.insert(edge.target_id.clone())
                    {
                        hydrate_node_rec(&edge.target_id, node_map, edges_by_src, visited)?
                    } else {
                        build_ref_item(&edge.target_id, &props)?
                    };
                    list.push_back(child_val);
                }
                list.fit()
            } else if parsed_edges.len() == 1 {
                let (edge, props) = &parsed_edges[0];
                if node_map.contains_key(edge.target_id.as_str())
                    && visited.insert(edge.target_id.clone())
                {
                    hydrate_node_rec(&edge.target_id, node_map, edges_by_src, visited)?
                } else {
                    build_ref_item(&edge.target_id, props)?
                }
            } else {
                let mut list = coll::List::new();
                for (edge, props) in parsed_edges {
                    let child_val = if node_map.contains_key(edge.target_id.as_str())
                        && visited.insert(edge.target_id.clone())
                    {
                        hydrate_node_rec(&edge.target_id, node_map, edges_by_src, visited)?
                    } else {
                        build_ref_item(&edge.target_id, &props)?
                    };
                    list.push_back(child_val);
                }
                list.fit()
            };

            a.insert(key_from_str(rel), val_item);
        }
    }

    Ok(Arc::new(a).fit())
}

/// Reconstructs the typed `kcats` association for `target_id` from an `EntityTreeSnapshot`
/// loaded out of `S_view`. Returns `Ok(None)` if `target_id` does not exist in the snapshot.
pub fn hydrate_typed_item(
    target_id: &str,
    snapshot: &EntityTreeSnapshot,
) -> Result<Option<Item>, Error> {
    let mut node_map: HashMap<&str, &NodeRecord> = HashMap::with_capacity(snapshot.nodes.len());
    for n in &snapshot.nodes {
        node_map.insert(n.id.as_str(), n);
    }
    if !node_map.contains_key(target_id) {
        return Ok(None);
    }
    let mut edges_by_src: HashMap<&str, BTreeMap<&str, Vec<&EdgeRecord>>> = HashMap::new();
    for e in &snapshot.edges {
        edges_by_src
            .entry(e.source_id.as_str())
            .or_default()
            .entry(e.relation.as_str())
            .or_default()
            .push(e);
    }
    let mut visited = std::collections::HashSet::new();
    visited.insert(target_id.to_string());
    let item = hydrate_node_rec(target_id, &node_map, &edges_by_src, &mut visited)?;
    Ok(Some(item))
}

/// Evaluates a swap quotation (`Item::List`, where `[]`/`🔳` is a no-op) on top of
/// `[old_val]` in a strict `functional` sandbox bounded by `max_steps`, returning the
/// resulting ToS item while discarding any scratch items left beneath ToS.
///
/// Errors without side effects if `prog_item` is not a list, if execution errors or
/// exceeds `max_steps`, or if the quotation leaves the stack completely empty.
pub async fn eval_swap_program(
    old_val: Item,
    prog_item: Item,
    max_steps: usize,
) -> Result<Item, Error> {
    let Item::List(ref list) = prog_item else {
        return Err(Error::expected(crate::fit!("program"), prog_item));
    };
    if list.is_empty() {
        return Ok(old_val);
    }
    let program = prog_item.try_fit()?;
    let mut stack = Stack::default();
    stack.push_front(old_val);
    let env = Environment {
        dictionary: FUNCTIONAL_SNIPPET_DICT.clone(),
        stack,
        program,
    };
    let mut done = eval_with_limit(env, max_steps).await?;
    if let Some(err) = get_error(&done) {
        return Err(err.clone());
    }
    if done.stack.is_empty() {
        return Err(Error::create(
            list!("swap-empty"),
            "swap program left stack empty",
            Option::<Item>::None,
        ));
    }
    Ok(done.pop())
}

/// Evaluates `code` against an optional `current` entity value in a strict `functional` sandbox
/// bounded by `max_steps`. Returns `Ok(None)` when the snippet leaves an empty stack or `🔳`/`[]`
/// (signaling deletion/tombstone).
pub async fn eval_snippet_on_entity(
    current: Option<Item>,
    code: &str,
    max_steps: usize,
) -> Result<Option<Item>, Error> {
    let program = serialize::parse(code.to_string()).map_err(|e| {
        Error::create(
            list!("snippet-parse"),
            &format!("failed to parse snippet: {e:?}"),
            Option::<Item>::None,
        )
    })?;
    let mut stack = Stack::default();
    if let Some(item) = current {
        stack.push_front(item);
    }
    let env = Environment {
        dictionary: FUNCTIONAL_SNIPPET_DICT.clone(),
        stack,
        program: program.fit(),
    };
    let mut done = eval_with_limit(env, max_steps).await?;
    if let Some(err) = get_error(&done) {
        return Err(err.clone());
    }
    if done.stack.is_empty() {
        return Ok(None);
    }
    let tos = done.pop();
    if let Item::List(ref l) = tos {
        if l.is_empty() {
            return Ok(None);
        }
    }
    Ok(Some(tos))
}

/// Applies a single `Snippet` event (`target_id`, `code`, optional `op`) directly to a
/// `GraphStore` view stream: hydrates `target_id`, evaluates `code` in the functional sandbox,
/// flattens the typed result, and atomically diffs into `view_stream_id`.
#[allow(clippy::too_many_arguments)]
pub async fn materialize_snippet_on_store(
    store: &mut GraphStore,
    view_stream_id: &str,
    target_id: &str,
    code: &str,
    op: Option<&str>,
    timestamp: i64,
    max_steps: usize,
    max_nodes: usize,
) -> Result<ViewDiffStats, Error> {
    if op == Some("tombstone") {
        return store
            .apply_view_entity_diff(view_stream_id, target_id, &[], &[], timestamp)
            .map_err(store_err);
    }
    let snapshot = store
        .load_view_entity_tree(view_stream_id, target_id)
        .map_err(store_err)?;
    let current = hydrate_typed_item(target_id, &snapshot)?;
    let next_opt = eval_snippet_on_entity(current, code, max_steps).await?;
    match next_opt {
        None => store
            .apply_view_entity_diff(view_stream_id, target_id, &[], &[], timestamp)
            .map_err(store_err),
        Some(next_item) => {
            let (nodes, edges) = flatten_typed_item(target_id, &next_item, max_nodes)?;
            store
                .apply_view_entity_diff(view_stream_id, target_id, &nodes, &edges, timestamp)
                .map_err(store_err)
        }
    }
}

fn stats_to_item(stats: &ViewDiffStats) -> Item {
    let mut a = assoc::AssociationContent::new();
    a.insert(
        key_from_str("nodes_upserted"),
        Item::Int(stats.nodes_upserted as i64),
    );
    a.insert(
        key_from_str("nodes_tombstoned"),
        Item::Int(stats.nodes_tombstoned as i64),
    );
    a.insert(
        key_from_str("edges_upserted"),
        Item::Int(stats.edges_upserted as i64),
    );
    a.insert(
        key_from_str("edges_tombstoned"),
        Item::Int(stats.edges_tombstoned as i64),
    );
    Arc::new(a).fit()
}

/// `graph-view-ensure`: `( view_id source_id_or_nil -- view_id )`
pub fn graph_view_ensure(view_id_item: Item, source_id_item: Item) -> axiom::ItemResult {
    let view_id: String = view_id_item.try_fit()?;
    let source_opt: Option<String> = match source_id_item {
        Item::List(ref l) if l.is_empty() => None,
        Item::String(ref s) if s.is_empty() => None,
        other => Some(other.try_fit()?),
    };
    let fallback_pk = [0u8; 32];
    with_store(|store| {
        store
            .ensure_view_stream(&view_id, source_opt.as_deref(), &fallback_pk)
            .map_err(store_err)?;
        if let Some(ref src) = source_opt {
            store
                .sync_view_persona_grants(&view_id, &[src.as_str()])
                .map_err(store_err)?;
        }
        Ok(())
    })?;
    Ok(view_id.fit())
}

/// `graph-view-apply`: `( view_id target_id typed_item_or_nil -- stats_assoc )`
pub fn graph_view_apply(
    view_id_item: Item,
    target_id_item: Item,
    typed_item: Item,
) -> axiom::ItemResult {
    let view_id: String = view_id_item.try_fit()?;
    let target_id: String = target_id_item.try_fit()?;
    let is_empty = matches!(&typed_item, Item::List(l) if l.is_empty());
    let (nodes, edges) = if is_empty {
        (Vec::new(), Vec::new())
    } else {
        flatten_typed_item(&target_id, &typed_item, DEFAULT_SNIPPET_MAX_NODES)?
    };
    let stats = with_store(|store| {
        store
            .apply_view_entity_diff(&view_id, &target_id, &nodes, &edges, now_unix())
            .map_err(store_err)
    })?;
    if stats.total_writes() > 0 {
        if let Ok(path) = resolve_db_path() {
            notify_local_stream(&path, &view_id);
        }
    }
    Ok(stats_to_item(&stats))
}

/// `graph-view-step`: `( view_id snippet_assoc -- stats_assoc )`
pub fn graph_view_step(
    view_id_item: Item,
    snippet_item: Item,
) -> Sometime<'static, axiom::ItemResult> {
    Sometime::Future(Box::pin(async move {
        let view_id: String = view_id_item.try_fit()?;
        let a = assoc::Associative::try_derive(snippet_item)?;
        let target_id = assoc_get_str(&a, "target")?
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| "root".to_string());
        let op = assoc_get_str(&a, "op")?;
        let code = assoc_get_str(&a, "code")?.unwrap_or_default();

        if op.as_deref() == Some("tombstone") {
            let stats = with_store(|store| {
                store
                    .apply_view_entity_diff(&view_id, &target_id, &[], &[], now_unix())
                    .map_err(store_err)
            })?;
            if stats.total_writes() > 0 {
                if let Ok(path) = resolve_db_path() {
                    notify_local_stream(&path, &view_id);
                }
            }
            return Ok(stats_to_item(&stats));
        }

        let current = with_store(|store| {
            let snap = store
                .load_view_entity_tree(&view_id, &target_id)
                .map_err(store_err)?;
            hydrate_typed_item(&target_id, &snap)
        })?;
        let next_opt = eval_snippet_on_entity(current, &code, DEFAULT_SNIPPET_MAX_STEPS).await?;
        let (nodes, edges) = match next_opt {
            None => (Vec::new(), Vec::new()),
            Some(next_item) => {
                flatten_typed_item(&target_id, &next_item, DEFAULT_SNIPPET_MAX_NODES)?
            }
        };
        let stats = with_store(|store| {
            store
                .apply_view_entity_diff(&view_id, &target_id, &nodes, &edges, now_unix())
                .map_err(store_err)
        })?;
        if stats.total_writes() > 0 {
            if let Ok(path) = resolve_db_path() {
                notify_local_stream(&path, &view_id);
            }
        }
        Ok(stats_to_item(&stats))
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use graph_store::generate_signing_key;

    #[tokio::test]
    async fn round_trip_flatten_hydrate_and_incremental_patch() {
        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_vec();
        let pk_hash = graph_store::pubkey_digest_32(&pk);
        let mut store = GraphStore::open_in_memory().unwrap();
        store
            .create_stream_with_auth(
                "alice_raw",
                &pk,
                "stream",
                false,
                graph_store::RAW_SIG_AUTH_MODE,
                Some(&pk_hash),
            )
            .unwrap();
        store
            .ensure_view_stream("view:alice_raw", Some("alice_raw"), &pk)
            .unwrap();

        // 1. Initial snippet with nested keyed map + external [ref ...]
        let s0 = materialize_snippet_on_store(
            &mut store,
            "view:alice_raw",
            "root",
            r#"[[type "SubverseIdentity"]
                [name "alice"]
                [has_email [[work [[type "EmailAddress"] [address "foo@bar.com"]]]
                            [home [[type "EmailAddress"] [address "alice@example.org"]]]]]
                [lives_in [ref "city_austin"]]]"#,
            None,
            100,
            DEFAULT_SNIPPET_MAX_STEPS,
            DEFAULT_SNIPPET_MAX_NODES,
        )
        .await
        .unwrap();
        assert_eq!(s0.nodes_upserted, 3);
        assert_eq!(s0.edges_upserted, 3);

        // 2. Patch just work email -> only 1 node upserted, 0 other writes!
        let s1 = materialize_snippet_on_store(
            &mut store,
            "view:alice_raw",
            "root",
            r#"[has_email work address] "bar@bar.com" assign"#,
            None,
            101,
            DEFAULT_SNIPPET_MAX_STEPS,
            DEFAULT_SNIPPET_MAX_NODES,
        )
        .await
        .unwrap();
        assert_eq!(s1.nodes_upserted, 1);
        assert_eq!(s1.nodes_tombstoned, 0);
        assert_eq!(s1.edges_upserted, 0);
        assert_eq!(s1.edges_tombstoned, 0);

        // 3. Remove home email via unassign -> tombstones 1 node + 1 edge
        let s2 = materialize_snippet_on_store(
            &mut store,
            "view:alice_raw",
            "root",
            r#"[has_email home] unassign"#,
            None,
            102,
            DEFAULT_SNIPPET_MAX_STEPS,
            DEFAULT_SNIPPET_MAX_NODES,
        )
        .await
        .unwrap();
        assert_eq!(s2.nodes_upserted, 0);
        assert_eq!(s2.nodes_tombstoned, 1);
        assert_eq!(s2.edges_upserted, 0);
        assert_eq!(s2.edges_tombstoned, 1);

        // 4. Hydrated tree matches expected state
        let snap = store
            .load_view_entity_tree("view:alice_raw", "root")
            .unwrap();
        let hydrated = hydrate_typed_item("root", &snap).unwrap().unwrap();
        let (re_nodes, re_edges) =
            flatten_typed_item("root", &hydrated, DEFAULT_SNIPPET_MAX_NODES).unwrap();
        assert_eq!(re_nodes.len(), 2);
        assert_eq!(re_edges.len(), 2);
        let s_noop = store
            .apply_view_entity_diff("view:alice_raw", "root", &re_nodes, &re_edges, 103)
            .unwrap();
        assert_eq!(s_noop.total_writes(), 0);
    }

    #[tokio::test]
    async fn address_book_200_entities_o1_patch_and_cascade_tombstone() {
        let sk = generate_signing_key();
        let pk = sk.verifying_key().to_bytes();
        let mut store = GraphStore::open_in_memory().unwrap();
        store
            .ensure_view_stream("view:contacts", None, &pk)
            .unwrap();

        for i in 0..200 {
            let tid = format!("contact_{i}");
            let code = format!(
                r#"[[type "Person"] [name "User {i}"] [has_email [[work [[type "EmailAddress"] [address "u{i}@old.com"]]]]]]"#
            );
            let st = materialize_snippet_on_store(
                &mut store,
                "view:contacts",
                &tid,
                &code,
                None,
                1000 + i as i64,
                DEFAULT_SNIPPET_MAX_STEPS,
                DEFAULT_SNIPPET_MAX_NODES,
            )
            .await
            .unwrap();
            assert_eq!(st.nodes_upserted, 2);
        }

        // Patch 1 nested email in contact_42 -> touches ONLY 1 node row!
        let st_patch = materialize_snippet_on_store(
            &mut store,
            "view:contacts",
            "contact_42",
            r#"[has_email work address] "u42@new.com" assign"#,
            None,
            2000,
            DEFAULT_SNIPPET_MAX_STEPS,
            DEFAULT_SNIPPET_MAX_NODES,
        )
        .await
        .unwrap();
        assert_eq!(st_patch.nodes_upserted, 1);
        assert_eq!(st_patch.nodes_tombstoned, 0);
        assert_eq!(st_patch.edges_upserted, 0);
        assert_eq!(st_patch.edges_tombstoned, 0);

        // Delete contact_42 -> cascades to contact_42 + contact_42/has_email/work + edge
        let st_del = materialize_snippet_on_store(
            &mut store,
            "view:contacts",
            "contact_42",
            "",
            Some("tombstone"),
            2001,
            DEFAULT_SNIPPET_MAX_STEPS,
            DEFAULT_SNIPPET_MAX_NODES,
        )
        .await
        .unwrap();
        assert_eq!(st_del.nodes_tombstoned, 2);
        assert_eq!(st_del.edges_tombstoned, 1);

        // contact_43 is completely untouched
        let snap43 = store
            .load_view_entity_tree("view:contacts", "contact_43")
            .unwrap();
        assert_eq!(snap43.nodes.len(), 2);
    }

    #[tokio::test]
    async fn sandbox_enforces_step_budget_and_blocks_impure_words() {
        // Infinite loop terminates cleanly at step budget
        let err_loop = eval_snippet_on_entity(None, "[✅] [] ⏳ ▶️", 200)
            .await
            .expect_err("infinite loop must fail with step-limit");
        assert!(
            format!("{err_loop:?}").contains("step budget"),
            "unexpected error: {err_loop:?}"
        );

        // Impure word is blocked
        let err_io = eval_snippet_on_entity(None, r#""/etc/passwd" file-out"#, 500)
            .await
            .expect_err("file-out must be blocked in sandbox");
        assert!(
            format!("{err_io:?}").contains("not defined"),
            "unexpected error: {err_io:?}"
        );

        // Untyped root is rejected (zero guessing)
        let untyped = eval_snippet_on_entity(None, r#"[[name "alice"]]"#, 500)
            .await
            .unwrap()
            .unwrap();
        assert!(flatten_typed_item("root", &untyped, 64).is_err());
    }
}
