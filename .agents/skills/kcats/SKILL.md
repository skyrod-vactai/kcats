---
name: kcats
description: Comprehensive reference, stack discipline rules, idioms, linter workflow, and verified Subverse corpus for writing programs in the kcats emoji concatenative programming language. Activate whenever writing, reading, debugging, or reviewing kcats (.kcats) programs or Subverse scripts.
---

# The `kcats` Programming Language — LLM Reference & Skill

`kcats` is an expressive, concatenative, stack-based programming language that uses emojis for core stack, flow-control, and collection combinators.

Whenever you write `kcats` code:
1. **Track the stack state explicitly** after every step (bottom-to-top: `[bottom ... Next-on-Stack Top-of-Stack]`).
2. **Use canonical emoji words** (never deprecated English aliases like `swap`, `clone`, `drop`, `shield`, `execute`, `dip`, `filter`, `map`, `lookup`).
3. **Build compositionally (bottom-up) and stay DRY**: Test small 1–5 line expressions in isolation before composing them into larger programs or wrapping them in `🩹` error handlers. Never copy-paste the same pipeline for two inputs—use `👥` / `🛡️` to reuse computed values (such as derived keys), `both` to run an operation on the top 2 stack items, or `🚜 ▶️` to map over a list of inputs!
4. **Verify correctness with the interpreter oracle (always with a timeout)**:
   `timeout 5s /home/v/workspace/kcats/target/debug/kcats -p '<program>'`
5. **Verify style with the pure-`kcats` idiom linter** (must output `🔳`):
   `timeout 5s /home/v/workspace/kcats/target/debug/kcats -p '"<path-to-file.kcats>" file-out slurp read "/home/v/workspace/kcats/corpus/lint.kcats" file-out slurp read ▶️'`
6. **Check verified Subverse & language examples on demand**:
   `/home/v/workspace/kcats/corpus/golden_examples.jsonl` contains 32 reviewed, lint-clean examples across `authentication`, `pipes`, `workflows`, `sandboxing`, `code_organization`, `loops`, `destructuring`, and `generators`.

---

## 1A. Idioms vs. Anti-Patterns (Writing *Good* `kcats`)

1. **Compose Combinator Outputs as Data (`🔗`), Don't Re-Wrap with `▶️`**:
   * Combinators like `🛡️` return a **program list**. To append more steps, join (`🔗`) onto that program directly instead of wrapping the whole expression in `[... ▶️ ...]`:
   * **Anti-pattern**: `["racecar" "hello"] [[reverse] 🛡️ ▶️ =] 🚜 ▶️`
   * **Idiom**: `["racecar" "hello"] [reverse] 🛡️ [=] 🔗 🚜 ▶️`
2. **Don't Drop Scratch Items at the End of Shielded Contexts (`🛡️`, `•🛡️`, `🚜`, `🧲`, `🤹`)**:
   * `🛡️`, `•🛡️` (which powers `🚜`!), `🧲`, and `🤹` **only inspect ToS** when the quotation finishes and automatically discard the entire scratch stack beneath ToS before restoring the outer stack! Never waste `🗑️` dropping leftover items beneath your final ToS value inside `🚜` or `🛡️`:
   * **Anti-pattern**: `1 16 1 range [[[[15 mod zero?] [🗑️ 🗑️ "FizzBuzz"]] [[3 mod zero?] [🗑️ 🗑️ "Fizz"]] [[5 mod zero?] [🗑️ 🗑️ "Buzz"]]] decide] 🚜 ▶️`
   * **Idiom**: `1 16 1 range [[[[15 mod zero?] ["FizzBuzz"]] [[3 mod zero?] ["Fizz"]] [[5 mod zero?] ["Buzz"]]] decide] 🚜 ▶️`
   * *(Contrast: if `decide` runs directly on the live outer stack—NOT inside `🚜`/`🛡️`—then items left beneath ToS remain on the live stack, so `🗑️` IS needed there.)*
3. **Use `set` Directly Without Converting Back to `list`**:
   * `set` is a first-class `sized` container: `sort` (`[1 3 3 2] set 🔳 sort` $\rightarrow$ `[1 2 3]`), `🚜`, `🧲`, `🪜`, `📏`, `📤`, and `contains?` all work natively on sets.
4. **Factor Repeated Pipelines with `both`, `🚜 ▶️`, `🛡️`, and `times`**:
   * **Anti-pattern**: `"a" encode key p2pk "a" encode key msg sign ... "c" encode key p2pk "c" encode key msg sign ...`
   * **Idiom**: Derive each key once (`[p2pk] 🛡️ ▶️`), apply identical transformations to 2 stack items with `both`, or map over $N$ items with `🚜 ▶️`.

---

## 1. Core Mental Model & Critical Rules

### Stack Orientation & Printing Order
* In source code, items pushed left-to-right pile up on the stack from bottom to top:
  * `1 2 3` $\rightarrow$ stack has `1` at bottom, `2` in middle (NoS), `3` on top (ToS).
  * **CRITICAL CLI PRINTING RULE**: At program exit, the `kcats` CLI prints the final stack **ToS-first** (`3 2 1`), matching `📸` (snapshot), which captures the stack as `[ToS NoS ... bottom]`! (Note: `[examples ...]` specs in stdlib files write expected stacks bottom-to-top, whereas raw CLI stdout prints ToS-first.)
* **Square brackets `[...]` are UNEVALUATED quotations**:
  * Writing `[expr1 expr2]` creates a literal list of words/items—it does **not** evaluate `expr1` or `expr2`! To build a list of evaluated results, compute them on the stack and combine with `pair`, `triplet`, `🎁`, `📮`, or `🚜 ▶️`.
* Binary operators (`-`, `/`, `<`, `>`, `<=`, `>=`, `mod`, `quot`, `exp`, `log`) operate in **natural left-to-right push order** (`[a b] -> a op b`):
  * `10 3 -` $\rightarrow$ `7`
  * `12 3 /` $\rightarrow$ `4`
  * `1 2 <` $\rightarrow$ `✅` (`2nd < ToS`)
  * `2 1 >` $\rightarrow$ `✅` (`2nd > ToS`)

### Booleans & Truthiness
* **True**: `✅` (self-inserting word). Any non-empty value (`1`, `"hi"`, `[1]`) is truthy!
* **False / Nothing / Empty List**: `🔳` (or `[]`). Both `🔳` and `""` (empty string) are falsy!
* **Logical Not**: `☯️` (`✅ ☯️` $\rightarrow$ `🔳`; `🔳 ☯️` $\rightarrow$ `✅`).
* **Short-circuit values**: `and` and `or` work on any items (`🔳 5 or` $\rightarrow$ `5`).

### Combinators Construct Programs vs. Execute Immediately
**CRITICAL DISTINCTION**: Many emoji combinators **return a new program (list) on the stack** rather than executing immediately! You must follow them with `▶️` to run them (or pass them to another combinator):
* **Construct a program (require `▶️` to run)**:
  * `🛡️`, `•🛡️`, `••🛡️` (shield)
  * `⚖️` (if-else builder), `when` (if-true builder)
  * `🪆` (recurrence builder), `🌀` (loop builder), `⏳` (while builder), `until`, `times`, `primrec`
  * `🪜` (step/foreach builder)
  * `🚜` (map builder), `🚜🔗` (flatMap builder), `🧲` (filter builder), `🪗` (reduce/fold builder)
  * `💯` (every? builder), `📣` (any? builder), `🎭` (complement builder)
  * `💉` (inject into list builder), `🩹` (error recovery builder), `🧤` (pattern matcher builder)
  * `🧹` (sweep generator into container builder)
  * `let` (lexical word definition builder)
* **Execute immediately (do NOT take an extra `▶️`)**:
  * `▶️` (execute ToS)
  * `↔️` (immediate branch: `[cond [yes] [no] ↔️]`)
  * `🪄`, `•🪄`, `••🪄` (dip under 1, 2, or 3 items)
  * `🐋`, `•🐋`, `••🐋` (dive under 1, 2, or 3 items and surface result to ToS)
  * `🎒` (pack template from stack), `⛏️` / `🏷️⛏️` / `#️⃣⛏️` (unpack/destructure)
  * `🔍` (nested lookup), `🤹` (juggle association keys into program)
  * `decide` (cond pairs), `bail`

---

## 2. Complete Emoji & Built-in Dictionary

### Stack Manipulation & Motion
| Emoji / Word | Name | Stack Effect `( Bottom ... Top -- Bottom ... Top )` | Notes / Example |
| :--- | :--- | :--- | :--- |
| `🗑️` | drop / trash | `( a -- )` | `[1 2 3 🗑️]` $\rightarrow$ `1 2` |
| `•🗑️` | dropdown | `( a b -- b )` | Drops 2nd item: `[1 2 3 •🗑️]` $\rightarrow$ `1 3` |
| `••🗑️` | dropdeep | `( a b c -- b c )` | Drops 3rd item: `[1 2 3 ••🗑️]` $\rightarrow$ `2 3` |
| `👥` | copy / twins | `( a -- a a )` | `[1 2 👥]` $\rightarrow$ `1 2 2` |
| `•👥` | copydown | `( a b -- a a b )` | Copies 2nd item in place: `[1 2 3 •👥]` $\rightarrow$ `1 2 2 3` |
| `••👥` | copydeep | `( a b c -- a a b c )` | Copies 3rd item in place: `[1 2 3 4 ••👥]` $\rightarrow$ `1 2 2 3 4` |
| `over` | over | `( a b -- a b a )` | Copies 2nd item to ToS: `[1 2 3 over]` $\rightarrow$ `1 2 3 2` |
| `under` | under | `( a b -- b a b )` | Copies ToS under 2nd item: `[1 2 3 under]` $\rightarrow$ `1 3 2 3` |
| `🔀` | swap | `( a b -- b a )` | `[1 2 3 🔀]` $\rightarrow$ `1 3 2` |
| `•🔀` | swapdown | `( a b c -- b a c )` | Swaps 2nd and 3rd items: `[1 2 3 •🔀]` $\rightarrow$ `2 1 3` |
| `••🔀` | swapdeep | `( a b c d -- b a c d )` | Swaps 3rd and 4th items: `[1 2 3 4 ••🔀]` $\rightarrow$ `2 1 3 4` |
| `🛟` | float | `( a b c -- b c a )` | Floats 3rd item to ToS: `[1 2 3 🛟]` $\rightarrow$ `2 3 1` |
| `⚓` | sink | `( a b c -- c a b )` | Sinks ToS to 3rd position: `[1 2 3 ⚓]` $\rightarrow$ `3 1 2` |
| `flip` | flip | `( a b c -- c b a )` | Swaps 1st and 3rd items: `[1 2 3 flip]` $\rightarrow$ `3 2 1` |
| `📸` | snapshot | `( ... -- ... [ToS ... bottom] )` | `[1 2 3 📸]` $\rightarrow$ `1 2 3 [3 2 1]` |
| `🧦` | evert | `( ... [a b c] -- c b a [old_ToS ...] )` | Context switch list & stack |
| `restore` | restore | `( ... [a b c] -- c b a )` | Replaces entire stack with list |

### Execution, Shielding & Dipping
| Emoji / Word | Name | Stack Effect | Description & Idiom |
| :--- | :--- | :--- | :--- |
| `▶️` | execute | `( [prog] -- * )` | Runs `[prog]` on the stack. |
| `🪄` | dip | `( a b [prog] -- (a->*) b )` | Hides `b`, runs `[prog]` on stack below, restores `b` to ToS. |
| `•🪄` | dipdown | `( a b c [prog] -- (a->*) b c )` | Hides top 2 items (`b c`), runs `[prog]`, restores `b c`. |
| `••🪄` | dipdeep | `( a b c d [prog] -- (a->*) b c d )` | Hides top 3 items, runs `[prog]`, restores them. |
| `🐋` | dive | `( a b [prog] -- b (a->res) )` | Equivalent to `🪄 🔀`: dips `[prog]` under `b`, then moves result to ToS! |
| `•🐋` | divedown | `( a b c [prog] -- b c (a->res) )` | Dips `[prog]` under top 2 items, floats result to ToS (`•🪄 🛟`). |
| `••🐋` | divedeep | `( a b c d [prog] -- b c d (a->res) )` | Dips `[prog]` under top 3 items, floats result to ToS. |
| `🛡️` | shield | `( [prog] -- [shielded_prog] )` | **Non-destructive evaluation!** When `▶️`d, runs `[prog]` on a copy of the stack and pushes ONLY its ToS result onto the original stack! E.g. `1 2 [=] 🛡️ ▶️` $\rightarrow$ `1 2 🔳`. |
| `•🛡️` | shielddown | `( [prog] -- [shielded_prog] )` | Protects all stack items **except ToS** (consumes ToS, pushes result). |
| `••🛡️` | shielddeep | `( [prog] -- [shielded_prog] )` | Protects all stack items **except top 2 items** (consumes top 2, pushes result). |
| `💉` | injection | `( [a b c] [prog] -- [injected_prog] )` | When `▶️`d, runs `[prog]` on an isolated stack with **`a` on ToS**, `b` on 2nd, `c` at bottom, returning `[final_ToS final_NoS ...]`. `10 [4 5 6] [* +] 💉 ▶️` $\rightarrow$ `10 [26]`. |

### Branching, Conditionals & Loops
| Emoji / Word | Name | Stack Effect / Signature | Crucial Details |
| :--- | :--- | :--- | :--- |
| `↔️` | branch | `( cond [yes] [no] -- * )` | **ASYMMETRIC `cond` RULE**: If `cond` is **truthy**, `↔️` **KEEPS `cond` on ToS** and runs `[yes]` (so start `[yes]` with `🗑️` if `cond` was just a boolean flag, or keep it if `cond` is a useful value like `verify`'s returned `msg_bytes`!). If `cond` is **falsy** (`🔳` / `""`), `↔️` **DROPS `cond`** and runs `[no]`! |
| `⚖️` | if / scales | `( [cond] [yes] [no] -- [if_prog] )` | Builds an if-program using `↔️`: runs `[cond]`; if truthy, **leaves `[cond]`'s truthy result on ToS** and runs `[yes]` (start `[yes]` with `🗑️` to discard it); if falsy, drops the falsy result and runs `[no]`. |
| `when` | when | `( [cond] [yes] -- [when_prog] )` | Equivalent to `🔳 ⚖️`. |
| `decide` | cond | `( [[ [c1] [b1] ] [ [c2] [b2] ] ...] -- * )` | Runs first `[bi]` whose `[ci]` passes. Automatically shields stack during `[ci]` tests, and leaves test result on ToS of `[bi]` (so `[bi]` usually starts with `🗑️` if it wants to discard the test result!). |
| `⏳` | while | `( [pred] [body] -- [while_prog] )` | **CRITICAL**: `⏳` is `[🔳 [▶️] 🪆]`. When `[pred]` runs, if true, **its truthy result remains on ToS when `[body]` starts**, unless `[pred]` didn't use `🛡️`. If you use `[...] 🛡️` as `[pred]`, **start `[body]` with `🗑️`** to drop the boolean test result! When `[pred]` returns `🔳` (false), `⏳` automatically drops the `🔳` and exits! |
| `until` | until | `( [pred] [body] -- [until_prog] )` | Runs `[body]` first, then checks `[pred]`. Stops when `[pred]` is true. Automatically drops predicate result before repeating `[body]`. |
| `🌀` | loop | `( flag [body] -- [loop_prog] )` | Takes initial boolean `flag` and `[body]`. Inside `[body]`, start with `🗑️` (to drop `flag`) and leave a new `flag` on ToS at the end of `[body]`. |
| `🪆` | recurrence | `( [pred] [body] [exit] [combinator] -- [rec_prog] )` | General recursion builder! Runs `[pred]`: if false (`🔳`), drops `🔳` and runs `[exit]`. If true (leaves truthy value on ToS!), runs `[body]`, pushes a copy of `[rec_prog]`, and runs `[combinator]`. For tail recursion, `[exit]` is `🔳` and `[combinator]` is `[▶️]`. |
| `times` | repeat N | `( [body] n -- [repeat_prog] )` | `[5] 3 times ▶️` $\rightarrow$ `5 5 5`. |
| `primrec` | primitive rec | `( n [exit] [combinator] -- [rec_prog] )` | `5 [1] [*] primrec ▶️` $\rightarrow$ `120` (factorial). |
| `bail` | short-circuit | `( val [prog] -- * )` | If `val` is truthy, runs `[prog]` (with `val` still on stack), else leaves `🔳`. |

### Lists, Strings, Sets & Collections
| Emoji / Word | Name | Stack Effect | Example |
| :--- | :--- | :--- | :--- |
| `📏` | count / length | `( container -- int )` | `[10 20 30] 📏` $\rightarrow$ `3`; `"abcd" 📏` $\rightarrow$ `4` |
| `🔗` | join / concat | `( c1 c2 -- c3 )` | `[1 2] [3 4] 🔗` $\rightarrow$ `[1 2 3 4]`; `"ab" "cd" 🔗` $\rightarrow$ `"abcd"` |
| `📤` | take (from front) | `( container -- rest_container first_item )` | `[10 20 30] 📤` $\rightarrow$ `[20 30] 10` (**Note: item is on ToS, rest is 2nd!**) |
| `pop` | pop (from end) | `( container -- butlast_container last_item )` | `[10 20 30] pop` $\rightarrow$ `[10 20] 30` |
| `📮` | put (append) | `( container item -- new_container )` | `[1 2] 3 📮` $\rightarrow$ `[1 2 3]`; `"fo" \o 📮` $\rightarrow$ `"foo"` |
| `•📮` | putdown | `( container skip item -- new_container skip )` | Appends `item` into `container` skipping over `skip`. |
| `prepend` | prepend | `( container item -- new_container )` | `[1 2] 0 prepend` $\rightarrow$ `[0 1 2]` |
| `🎁` | wrap | `( item -- [item] )` | `5 🎁` $\rightarrow$ `[5]` |
| `🍫` | unwrap | `( [a b c] -- a b c )` | `[1 2 3] 🍫` $\rightarrow$ `1 2 3`; `[foo] 🍫` pushes bare word `foo` |
| `first` / `second` / `last` | accessors | `( ordered -- item )` | `[10 20 30] second` $\rightarrow$ `20` |
| `rest` / `butlast` | slices | `( ordered -- subcontainer )` | `[10 20 30] rest` $\rightarrow$ `[20 30]` |
| `slice` | slice | `( ordered start end -- sub )` | `"foobar" 0 3 slice` $\rightarrow$ `"foo"` (negative = from end; `0` as `end` with negative `start` slices to end: `"foobar" -3 0 slice` $\rightarrow$ `"bar"`) |
| `cut` | split at idx | `( sized idx -- second_half first_half )` | `[a b c d e] 3 cut` $\rightarrow$ `[d e] [a b c]` (**first half is on ToS!**) |
| `reverse` | reverse | `( ordered -- reversed )` | `[1 2 3] reverse` $\rightarrow$ `[3 2 1]` |
| `range` | integer range | `( start end step -- [nums] )` | `1 5 1 range` $\rightarrow$ `[1 2 3 4]` (`end` is exclusive) |
| `sort` | sort by key | `( list [key_prog] -- sorted_list )` | `[3 1 2] 🔳 sort` $\rightarrow$ `[1 2 3]`; `["bb" "a"] [📏] sort` $\rightarrow$ `["a" "bb"]` |
| `pair` / `triplet` | tuple builders | `( a b -- [a b] )` | `1 2 pair` $\rightarrow$ `[1 2]` |
| `zip` | zip lists | `( keys vals -- [[k1 v1] ...] )` | `[a b] [1 2] zip` $\rightarrow$ `[[a 1] [b 2]]` |
| `indexed` | enumerate | `( list -- [[0 x0] [1 x1] ...] )` | `[a b] indexed` $\rightarrow$ `[[0 a] [1 b]]` |
| `flatten` | flatten tree | `( nested_list -- flat_list )` | `[1 [2 [3 4]] 5] flatten` $\rightarrow$ `[1 2 3 4 5]` |
| `interpose` | interpose | `( ordered sep -- ordered )` | `[1 2 3] 0 interpose` $\rightarrow$ `[1 0 2 0 3]` |
| `set` | to set | `( list_or_str -- set )` | `[1 2 2 3] set` $\rightarrow$ `[1 2 3] set` |
| `contains?` | membership | `( container item -- bool )` | `[1 2 3] 2 contains?` $\rightarrow$ `✅`; `"food" "foo" contains?` $\rightarrow$ `✅` |
| `intersection` / `difference` | set ops | `( c1 c2 -- set )` | `[1 2 3] [2 3 4] intersection` $\rightarrow$ `[2 3] set` |

### Sequence Combinators (Map, Filter, Fold, Quantifiers)
All of these construct a program — follow with `▶️` to execute!
| Emoji / Word | Name | Stack Effect (when followed by `▶️`) | Notes & Examples |
| :--- | :--- | :--- | :--- |
| `🚜` | map (tractor) | `( list [transform] 🚜 ▶️ -- new_list )` | Runs `[transform]` on each item (with `•🛡️` shielding the rest of the stack! Can read lower stack items without consuming them!). `[1 2 3] [2 *] 🚜 ▶️` $\rightarrow$ `[2 4 6]`. `10 [1 2 3] [+] 🚜 ▶️` $\rightarrow$ `10 [11 12 13]`. |
| `🚜🔗` | flatMap | `( list [transform] 🚜🔗 ▶️ -- joined )` | `[1 2 3] [👥 pair] 🚜🔗 ▶️` $\rightarrow$ `[1 1 2 2 3 3]`. |
| `🧲` | filter (magnet) | `( list [pred] 🧲 ▶️ -- filtered_list )` | Automatically shields `[pred]`! `[1 2 3 4] [odd?] 🧲 ▶️` $\rightarrow$ `[1 3]`. |
| `🪗` | reduce (accordion) | `( non_empty_list [reducer] 🪗 ▶️ -- val )` | Takes 1st item as initial accumulator, steps through rest: `[1 2 3 4] [+] 🪗 ▶️` $\rightarrow$ `10`. |
| `🪜` | step (ladder) | `( ... list [body] 🪜 ▶️ -- ... )` | Unpacks items one by one onto the stack and runs `[body]` directly on the live stack. E.g., fold with initial value: `0 [1 2 3 4] [+] 🪜 ▶️` $\rightarrow$ `10`. |
| `💯` | every? (100%) | `( list [pred] 💯 ▶️ -- bool )` | `[2 4 6] [even?] 💯 ▶️` $\rightarrow$ `✅`. To test a single value against a list of predicates: `12 [[even?] [positive?]] [▶️] •🛡️ 💯 ▶️` $\rightarrow$ `12 ✅`. |
| `📣` | any? (megaphone) | `( list [pred] 📣 ▶️ -- bool )` | `[1 3 4] [even?] 📣 ▶️` $\rightarrow$ `✅`. |
| `🎭` | complement | `( [pred] 🎭 -- [not_pred] )` | Negates a predicate program: `[1 2 3 4] [odd?] 🎭 🧲 ▶️` $\rightarrow$ `[2 4]`. |
| `both` | apply to top 2 | `( a b [prog] both -- (a->a') (b->b') )` | **Immediate** (no `▶️`): `1 2 [inc] both` $\rightarrow$ `2 3`. |
| `both?` | test top 2 | `( a b [pred] both? -- bool )` | **Immediate** (no `▶️`): `1 3 [odd?] both?` $\rightarrow$ `✅`. |

### Templates, Destructuring & Pattern Matching
| Emoji / Word | Name | Stack Effect | Example |
| :--- | :--- | :--- | :--- |
| `🎒` | pack (backpack) | `( itemN ... item1 [template] -- [filled] )` | **Immediate!** `1️⃣` is ToS ( beneath template), `2️⃣` is 2nd item, etc. `✂️1️⃣` splices a list into the template. Consumes $K$ items where $K$ is the highest index placeholder used! E.g. `10 [20 30] [1️⃣ 2️⃣ ✂️1️⃣] 🎒` $\rightarrow$ `[[20 30] 10 20 30]`. |
| `⛏️` | unpack (pick) | `( data pattern -- [indexed_vals] assoc_named_vals )` | Matches `data` against `pattern` using `1️⃣`..`9️⃣`, `🏷️name`, `_`, and up to **one** splice per list at any position (`✂️1️⃣`, `✂️🏷️name`, or `✂️_`). |
| `#️⃣⛏️` | unpack to stack | `( data pattern -- valN ... val1 )` | Places `1️⃣` on ToS, `2️⃣` second, etc.! `[10 [20 30]] [1️⃣ [2️⃣ 3️⃣]] #️⃣⛏️` $\rightarrow$ `30 20 10`. |
| `🏷️⛏️` | unpack to assoc | `( data pattern -- assoc )` | `[10 20] [🏷️x 🏷️y] 🏷️⛏️` $\rightarrow$ `[[x 10] [y 20]] association`. |
| `🧤` | pattern match | `( data [ [pat1 [prog1]] [pat2 [prog2]] ] 🧤 ▶️ -- * )` | Runs first matching pattern's program with `1️⃣, 2️⃣...` unwrapped on stack (`1️⃣` at bottom, highest index on ToS). |

### Associations (Dictionaries / Maps)
In `kcats`, any list of `[key value]` pairs like `[[name "Laptop"] [price 1000]]` can be queried directly with `🔍`, `assign`, or `update` (which auto-promote lists of pairs to `association`).
| Emoji / Word | Name | Stack Effect | Example |
| :--- | :--- | :--- | :--- |
| `🔍` | lookup | `( assoc_or_pairs [key_path] -- val )` | **Immediate!** `[[a 1] [b [[c 2]]]] [b c] 🔍` $\rightarrow$ `2`. Returns `🔳` if not found. Works with list indices too: `[[10 20] [30 40]] [1 0] 🔍` $\rightarrow$ `30`. |
| `assign` | assoc-in | `( assoc [key_path] val -- new_assoc )` | `[[a 1]] [b c] 99 assign` $\rightarrow$ `[[a 1] [b [[c 99]] association]] association` |
| `update` | update-in | `( assoc [key_path] [prog] -- new_assoc )` | `[[a 1] [b 2]] [b] [10 +] update` $\rightarrow$ `[[a 1] [b 12]] association` |
| `unassign` | dissoc-in | `( assoc [key_path] -- new_assoc )` | `[[a 1] [b 2]] [a] unassign` $\rightarrow$ `[[b 2]] association` |
| `label` | stack to assoc | `( valN ... val1 [key1 ... keyN] -- assoc )` | Pairs `key1` with **ToS (`val1`)**, `key2` with 2nd (`val2`), etc.: `"Alice" 30 [age name] label` $\rightarrow$ `[[age 30] [name "Alice"]] association` |
| `🤹` | juggle | `( assoc [k1 k2 ...] [prog] -- assoc result )` | **Immediate!** Extracts keys onto stack with **`k1` on ToS**, `k2` 2nd, etc., runs `[prog]` shielded (`••🛡️`) so `assoc` is preserved beneath the result! `[[x 3] [y 4]] [x y] [[👥 *] both + sqrt] 🤹` $\rightarrow$ `[[x 3] [y 4]] association 5`. |

### Generators (Lazy Infinite / Streaming Sequences)
Generators live on the stack (usually wrapped inside a list context and run with `reap` or `assemble`):
* **`assemble`** `( list [gen_pipeline] -- result )`: Turns `list` into a generator (`liberator`), runs `[gen_pipeline]` inside an isolated stack (`💉`), and returns the top result!
  * Example: `[1 2 3 4 5 6] [[odd?] keep [10 *] each 2 taker collect] assemble` $\rightarrow$ `[10 30]`
* **`reap`** `( [state_and_gen_pipeline] -- result )`: Runs a self-contained generator pipeline inside an isolated stack and extracts the final result, discarding leftover generator state!
  * Example: `[integers generator 1 dropper [👥 *] each 5 taker collect] reap` $\rightarrow$ `[1 4 9 16 25]`
* **Generator Transformers**:
  * `each` `( gen [transform] -- gen' )`: Lazy map.
  * `keep` `( gen [pred] -- gen' )`: Lazy filter.
  * `taker` `( gen n -- gen' )`: Take at most `n` items.
  * `dropper` `( gen n -- gen' )`: Drop first `n` items.
  * `catcher` `( gen [pred] -- gen' )`: Take while `[pred]` is true.
  * `skipper` `( gen [pred] -- gen' )`: Drop while `[pred]` is true.
  * `partition` `( gen n -- gen' )`: Chunk stream into lists of size `n`.
  * `joiner` `( gen_of_lists -- flat_gen )`: Flatten stream of lists.
  * `indexer` `( gen -- indexed_gen )`: Yields `[0 item0]`, `[1 item1]`, ...
* **Generator Consumers**:
  * `collect` `( gen -- gen [items] )`: Gather all items into a list.
  * `🧹` `( gen container -- [sweep_prog] )`: Gather items into `container` (e.g. `"" 🧹 ▶️` to collect characters into a string).
  * `fold` `( gen [reducer] -- result )`: Fold stream using first item as initial accumulator.
  * `cram` `( gen init [reducer] -- result )`: Fold stream with explicit `init` value.
  * `frequencies` `( gen -- freq_assoc )`: Count occurrences of each item in stream! E.g. `"mississippi" [frequencies] assemble`.
  * `group` `( gen [key_prog] -- grouped_assoc )`: Group stream items into an association by `[key_prog]`.

### Local Words (`let`), Strings, JSON & Error Handling
* **Local definitions (`let`)**:
  ```kcats
  [[square [👥 *]]
   [sum-squares [[square] 🚜 ▶️ [+] 🪗 ▶️]]]
  [[1 2 3 4] sum-squares]
  let ▶️
  ;; -> 30
  ```
* **Modules & Sandboxing (`inscribe`, `localize`, `confine`, `dictionary`)**:
  * **CRITICAL MODULE `[spec]` ORDER**: In module word definitions (`[[word [[spec [[in1 in2 ...] [out1 ...]]] [definition [...]]]]]`), `[spec]` lists stack inputs and outputs **ToS-first** (`in1` is ToS, `in2` is 2nd, etc.), and `kcats` enforces input types at runtime!
  * **UNION `[spec]` SLOTS**: Polymorphic named slots can list multiple allowed types (`[[[Type1 Type2 ...] param_name]]`) for $O(1)$ union validation (e.g. `[[[SubverseIdentity Stream string] target]]`), accepting an item if it matches any type in the union.
  * To inscribe a serialized module and run a program using its words:
    ```kcats
    dictionary
    "[[sanitize [[definition [\"[REDACTED]\"]]]] [tag-sender [[definition [[from] 🔀 assign]]]]]" encode
    inscribe 🔀 🎁 [[[text "secret"] [id 1]] "alice" tag-sender [text] [🗑️ sanitize] update] localize
    ```
  * To **sandbox** an untrusted program in a pure-functional dictionary (all 17 I/O, network, filesystem, channel, timer, cache, database, concurrency, and RNG axioms stripped), use the built-in **`functional`** word (`src/kcats/stdlib/dictionary.kcats`) with `confine`:
    ```kcats
    functional [untrusted-program] confine
    ```
    * **CRITICAL `resolve` RULE** (when revoking specific subsets of words manually): Entries in `dictionary [words]` are keyed by their **module-namespaced** word (`<module_hash>/file-out`). Always `resolve` each word before `🎁 unassign`:
    ```kcats
    dictionary [words] [[file-in file-out socket serversocket] [resolve 🎁 unassign] 🪜 ▶️] update
    [untrusted-program] confine
    ```
* **Multi-threaded Pipes & Channels (`handoff`, `fork`, `animate`, `attend`, `timer`)**:
  * **CRITICAL PIPE LIFECYCLE RULE**: A `handoff` channel only signals end-of-stream (`🔳`) when **all** sender copies are closed or dropped! When you `fork` a producer or worker environment, it inherits a copy of the entire outer stack. Always clean the forked worker's stack with `🎁 restore` (or `pair reverse restore` for `[in_pipe out_pipe]`) so it doesn't hold extra unused pipe clones, and drop (`🗑️` / `•🗑️`) the main thread's copy of `in_pipe` before collecting from `out_pipe`!
  * **CRITICAL `restore` ORDERING RULE**: `[a b] restore` places `a` at the **bottom** of the new stack and `b` on **ToS**! So if the stack is `in_pipe out_pipe`, `pair` makes `[in_pipe out_pipe]`; use `pair reverse restore` if you want `in_pipe` on bottom and `out_pipe` on top.
  * **CRITICAL `🎒` NESTING RULE**: When packing a template with `🎒` inside a quotation that will itself be passed to a combinator (like `🪜`, `🚜`, `⚖️`, `⏳`) which internally uses `🎒`, **do not leave `1️⃣` visible to the outer `🎒`**! Either run `🎒` first before building the outer combinator, or wrap the inner code so `🎒` runs dynamically at execution time (`[[[...] 🎒 fork animate]] 🍫 ▶️`).
  * **Multiplexing with `attend`**: `[pipe1 pipe2] attend` waits for the first ready pipe and returns `[ready_pipe item_or_nothing]`. Combine with `10 timer` for non-blocking timeouts!
* **Cryptographic Authentication, Key Agreement & Composable Locks (`key`, `sign`, `verify`, `dh-key`, `dh-shared`, `hkdf`, `aead-seal`, `aead-open`, `hash`, `authenticate`, `p2pk`, `delegated`, `threshold`)**:
  * Loaded by default from `crypto-builtins` and `src/kcats/stdlib/crypto.kcats`!
  * `"seed" encode key` $\rightarrow$ Ed25519 keypair association (`[secret]` can be stripped with `[secret] unassign`, or pass directly to `p2pk` / `delegated`).
  * `keypair "msg" encode [sign] 🛡️ ▶️` $\rightarrow$ `keypair msg_bytes sig_bytes`.
  * `keypair msg_bytes sig_bytes verify` $\rightarrow$ returns `msg_bytes` (truthy) if valid, or `🔳` if invalid!
  * `"dh-seed" encode dh-key` $\rightarrow$ X25519 Diffie-Hellman keypair association (`32 random dh-key` for random); `my_dh their_dh dh-shared` $\rightarrow$ 32-byte shared secret `bytes`.
  * `secret_bytes salt_or_🔳 info_or_🔳 hkdf` $\rightarrow$ 32-byte HKDF-SHA256 derived `bytes`.
  * `key_bytes context_or_🔳 aad_or_🔳 plaintext aead-seal` / `aead-open` $\rightarrow$ ChaCha20-Poly1305 AEAD (`context` = `🔳` uses a random 12-byte nonce prefix; non-empty `context` derives a deterministic HKDF subkey+nonce; `aead-open` returns `🔳` on auth failure).
  * `item hash` $\rightarrow$ SHA-256 `bytes` (hashes `bytes` directly, `string` via `encode`, or canonicalizes lists/programs via `🎁 emit encode hashbytes`).
  * **Universal `authenticate` `( script-hash script proof-list -- msg-bytes-or-🔳 )`**:
    1. Verifies `hash(script) == script-hash` **before** parsing or executing `script`.
    2. Evaluates the parsed lock program inside a pure-functional `environment` (`functional` dictionary + `proof-list` stack) with a 100,000-step budget (`evaluate-bounded`).
    3. Built-in composable lock constructors: `keypair p2pk`, `keypair delegated` (direct `[sig msg]` or recursive `[delegation-sig child-script child-proof]`), and `[member-hashes] M threshold` ($M$-of-$N$ multisig & nested MAST policy trees; uses `set` directly since `sort`, `🚜`, `📏`, and `📤` all work natively on sets).
* **String formatting & conversion**:
  * `[val1 val2] "Hello {}, you have {} messages" format` $\rightarrow$ `"Hello Alice, you have 5 messages"`
  * `42 string` $\rightarrow$ `"42"`; `"42" number` $\rightarrow$ `42`
  * `97 character` $\rightarrow$ `\a`; `\a number` $\rightarrow$ `97`
  * `[97 98 99] string` $\rightarrow$ `"abc"`
  * `"{\"a\": 1}" decodejson` $\rightarrow$ `[["a" 1]] association`; `encodejson` converts back.
* **Error Recovery (`🩹`)**:
  * `[risky_prog] [handler_prog] 🩹 ▶️`
  * If `[risky_prog]` fails, the stack is restored to its snapshot before `[risky_prog]`, the error object is pushed on ToS, and `[handler_prog]` runs (typically starting with `🗑️` to drop the error object).
* **Property Graph & Verifiable Stream Axioms (`--features database`, `KCATS_DB=<path>`)**:
  * **Structural Graph Queries & Reactive Subscriptions (`graph-query`, `graph-watch`, & pure generators)**:
    * `constraints returns graph-query` `( [list constraints] [sized returns] -- [list rows] )`
    * `constraints returns graph-watch` `( [list constraints] [sized returns] -- [pipe] )` $\rightarrow$ returns a reactive `GraphWatch` pipe (`📤`, `attend`, `liberator`) emitting plain row associations (identical to `graph-query`), catching up from SQLite and pushing incremental `_row_id` deltas as matching data commits; accepts `[after <row_id>]` (default `0`).
    * `graph-frontier` `( -- int )`, `cursor-name [prog] cursor` `( string [prog] -- old_int )` (`"c" [] cursor` reads, `"c" [42] cursor` sets, `"c" [inc] cursor` increments) compose resumable windowing policies cleanly on top of `[after <row_id>]`.
    * `constraints returns graph-cypher` `( [list constraints] [sized returns] -- [string cypher] )` *(pure—available inside `functional` sandboxes)*
    * `target stream-clauses` `( item -- [list constraints] )` and `target stream-query` `( item -- [list constraints] [list returns] )` *(pure—available inside `functional` sandboxes)* generate composable `graph-query` / `graph-watch` filters for one or more streams (`stream-query` yields `stream-clauses [n?]`).
    * Variables end with `?` (`s?`, `p?`, `e?`); properties use `s?.name` or `[s? name]`.
    * **Node clauses** (up to 3-arity; default 3rd-slot atomic value matches `name`):
      * `[p? Person]` — label only
      * `[s? Person "Clara Mercer"]` (or `[topic? Topic 1️⃣]`) — label + default `name` equality
      * `[s? Person [[gender "female"] [birth_year [1980 >=]]]]` — label + property constraints
      * `[s? [[id "person_clara"]]]` — property constraints without label
    * **Property Matching (`[prop val_or_pred]` on nodes or edges)**:
      * Atomic 2nd item (`"Alice"`, `1903`, `✅`) $\rightarrow$ equality (`["Alice" =]`).
      * Square-bracketed 2nd item `[...]` $\rightarrow$ **unary postfix `kcats` predicate** run with the property on ToS:
        * `[]` $\rightarrow$ truthiness (`IS NOT NULL AND <> ''`)
        * `[☯️]` $\rightarrow$ falsy / null / empty (`IS NULL OR = ''`)
        * `[20 >]`, `[5 >=]`, `["Alice" = ☯️]` (`<>`), `[1800 1900 between?]`
        * `["Mercer" contains?]`, `["A" starts?]`, `["Z" ends?]`, `[["Boulder" "Denver"] 🔀 contains?]` (`IN`)
        * `[zero?]`, `[positive?]`, `[negative?]`, `[even?]`, `[odd?]`
        * `[[[6 >] [10 <] [odd?]] [▶️] 💯]` (`AND`) and `[[[6 <] [10 >]] [▶️] 📣]` (`OR`)
    * **Edge clauses**:
      * Directed (`->`): bare word `[s? child_of p?]`, `[a? rel? knows [[trust [5 >=]]] b?]`
      * Undirected (`-`): bracketed list `[a? [spouse_of] b?]`, `[me? [child_of spouse_of] kin?]`
      * Variable-length (`*min..max`): `[f? part_of [1 4] anc?]`, `[me? e? [child_of spouse_of] [1 3] kin?]` (`e?.depth` accesses hop count)
    * **Optional, Postfix `where` & Modifiers** (all composable in `constraints` via `🔗` and `🎒`):
      * `[optional [s? child_of p?] [p? Person]]`
      * `[where [rec?.id seed?.id = ☯️]]`, `[where [p?.price p?.qty * 100 >]]`
      * `[distinct]`, `[order-by [p?.birth_date asc]]`, `[limit 10]`, `[skip 5]`
    * **Example**:
      ```kcats
      [[s? Person "Clara Mercer"]
       [optional [s? child_of p?]]
       [optional [s? [sibling_of] sib?]]
       [p? Person] [sib? Person]]
      [[person s?.name]
       [parents [collect distinct p?.name]]
       [siblings [collect distinct sib?.name]]]
      graph-query
      ```
  * **String Cypher, FTS5 & Spreading Activation**:
    * `"MATCH (n:Person) WHERE n.name = $name RETURN n.id" [[name "Alice"]] cypher`
    * `"my_stream" "CREATE (n:Note {name: $title})" [[title "Hi"]] cypher-write`
    * `"Clara" 5 graph-fts` $\rightarrow$ list of matching node IDs
    * `["person_clara"] 2 graph-activate` $\rightarrow$ degree-normalized spreading activation results
  * **Append-Only Streams & Merkle Verification**:
    * `"my_stream" pubkey_bytes 🔳 graph-stream` $\rightarrow$ registers stream (`✅` instead of `🔳` for AEAD-encrypted chunks)
    * `"my_stream" [[type "Note"] [name "Hello"] [tag "demo"]] graph-node` $\rightarrow$ appends node with top-level attributes, returns derived `node_id` (`"note_hello"`)
    * `"my_stream" [[source "n1"] [relation "references"] [target "n2"] [weight 5]] graph-edge` $\rightarrow$ appends edge with top-level attributes
    * `"my_stream" "n1" graph-tombstone` $\rightarrow$ appends tombstone
    * `"my_stream" keypair 🔳 stream-seal` $\rightarrow$ seals unsealed events into a Merkle chunk & returns signed `StreamHead` JSON
    * `"my_stream" 0 🔳 stream-chunk` $\rightarrow$ reconstructs `VerifiedChunk` JSON (with RFC 6962 inclusion proof) directly from SQLite
    * `head_json chunk_json 🔳 stream-ingest` $\rightarrow$ verifies signature + Merkle proof and ingests into SQLite
    * `"my_stream" key_or_secret stream-unlock` $\rightarrow$ registers key in keyring and promotes buffered `opaque_chunks` into live `nodes`/`edges`
    * `"my_stream" tree_size root_hash stream-freeze` $\rightarrow$ freezes a revoked stream at `(tree_size, root_hash)` so pre-compromise chunks verify while newer heads are rejected
  * **P2P Networking (`libp2p` Swarm, DHT & Native Stream Pipes)**:
    * `default-peer` (or `[[db "..."] [bootstrap [...]] [ephemeral 🔳]] peer-start`) $\rightarrow$ starts/returns a `libp2p` swarm peer handle (QUIC, TCP/Noise/Yamux, Relay v2, DCUtR, AutoNAT, mDNS, Kademlia DHT); `peer multiaddr peer-connect` dials a peer; `peer peer-stop` shuts down.
    * `default-peer stream-create` $\rightarrow$ creates a new encrypted, signed, DHT-shared stream and returns a writable `StreamIn` pipe (`📮` appends & seals any `kcats` value; `stream-info` inspects `[id pubkey key secret ...]`; `peer existing_id stream-open` resumes across restarts).
    * `peer [[id "..."] [pubkey ...] [key ...]] stream-sync` $\rightarrow$ discovers providers via DHT/peers, verifies proofs, and syncs missing chunks into SQLite (omit `key` to replicate blind `opaque_chunks` for durability!).
    * `peer target stream-follow` $\rightarrow$ persistently marks one or more streams as followed in SQLite (`followed = 1`, optional `[share ✅]`) and starts background P2P swarming; `peer target stream-unfollow` clears persistent follow state and halts background P2P syncing. Compose with `target stream-query graph-watch` (or `stream-clauses`) to subscribe to SQLite updates reactively.
  * **Script-Authenticated Streams (`authenticate` Locks) & Root Identity Lifecycle**:
    * `p2pk-auth`, `root child delegate-auth` (works with both Ed25519 root keys and `threshold-auth` via `delegated-by`), and `member_locks M signer_keys threshold-auth` build `[[lock ...] [script-hash ...] [signer ...] [root-id ...]]` bundles passable directly to `stream-open` (including in-place signer rotation on an existing `[id "..."]`!).
    * `peer root_key_or_auth root-create` creates/opens a cold `kind="root"` stream (only permits `RootOp` `assign`, `revoke`, `revoke-self`, never child delegations); `root-assign` delegates, `root-revoke` revokes a child (with optional pre-compromise checkpoints), `root-revoke-self` permanently kills the root identity (sticky; root forks also kill the identity), and `root_id identity-status` queries the local lifecycle cache.

