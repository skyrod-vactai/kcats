use kcats::axiom;
use kcats::serialize::{self, Emit};
use kcats::types::container::environment::Environment;

async fn eval_turn(env: &mut Environment, code: &str) -> String {
    serialize::parse_input(env, code.to_string()).expect("parse kcats");
    let taken = std::mem::take(env);
    *env = axiom::eval(taken).await;
    env.stack.to_list().iter().emit()
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn animate_task_pipe_await_attend_error_raii_drop_and_halt() {
    kcats::config::configure_platform();

    // 1. launch + 📤 yields finished Environment once, then 🔳 (EOF)
    let mut env = Environment::default();
    let out1 = eval_turn(&mut env, "[10 20 +] launch 📤 [stack] 🔍 🔀 📤 •🗑️").await;
    assert!(
        out1.contains("30") && out1.contains("🔳"),
        "expected finished stack [30] and subsequent EOF 🔳, got: {out1}"
    );

    // 2. Unwound runtime errors inside background task are surfaced in pipe-info and 📤
    let mut env_err = Environment::default();
    let err_out = eval_turn(
        &mut env_err,
        r#"["oops" 2 +] launch 40 sleep pipe-info 👥 [status] 🔍 🔀 [error] 🔍 [reason] 🔍"#,
    )
    .await;
    assert!(
        err_out.contains("errored") && err_out.contains("type mismatch"),
        "expected errored status + 'type mismatch' reason, got: {err_out}"
    );

    // 3. attend wakes on whichever animated TaskPipe finishes first ([pipe item])
    let mut env_attend = Environment::default();
    let attend_out = eval_turn(
        &mut env_attend,
        r#"[150 sleep "slow"] launch [15 sleep "fast"] launch pair attend [1] 🔍 [stack] 🔍"#,
    )
    .await;
    assert!(
        attend_out.contains("\"fast\""),
        "expected attend to wake on fast task first, got: {attend_out}"
    );

    // 4. RAII Drop Cancellation: dropping the TaskPipe handle (🗑️) aborts the task AND drops
    //    pipes owned exclusively by that task (senders drops to 0 -> receiver hits 🔳 EOF)!
    let mut env_raii = Environment::default();
    // Split handoff into [receiver_pipe, sender_pipe]; move sender_pipe exclusively into the
    // background task so outer stack holds ONLY [receiver_pipe, task_pipe] (task_pipe on ToS).
    let _ = eval_turn(
        &mut env_raii,
        r#"
        handoff 👥 receiver 🔀 sender
        [🗑️ 15 sleep 1️⃣ "tick" 📮 🗑️] 🎒
        [0 200 1 range 1️⃣ 🪜 ▶️] 🎒
        launch
        "#,
    )
    .await;

    // Take 1 live tick while task_pipe stays alive on stack!
    // 📤 pushes [pipe, value] (value on ToS, pipe beneath):
    // [receiver_pipe, task_pipe] -> 🔀 -> [task_pipe, receiver_pipe] -> 📤 -> [task_pipe, receiver_pipe, "tick"]
    let first_tick = eval_turn(&mut env_raii, "🔀 📤").await;
    assert!(
        first_tick.contains("\"tick\""),
        "expected background task to emit ticks while handle is on stack, got: {first_tick}"
    );

    // Drop "tick" (🗑️), swap task_pipe to ToS (🔀), and DROP task_pipe (🗑️)!
    let _ = eval_turn(&mut env_raii, "🗑️ 🔀 🗑️").await;

    // Now receiver_pipe is sole item on stack, and sender inside the aborted task was dropped!
    // Taking from receiver_pipe hits EOF (🔳) and pipe-info shows [senders 0]!
    let post_drop = eval_turn(&mut env_raii, "30 sleep 📤 🔀 pipe-info [senders] 🔍").await;
    assert!(
        post_drop.contains("0") && post_drop.contains("🔳"),
        "expected senders == 0 and 🔳 EOF immediately after TaskPipe dropped, got: {post_drop}"
    );

    // 5. Explicit `halt` stops a running task immediately even when a cloned handle (👥) still exists!
    let mut env_halt = Environment::default();
    let halt_out = eval_turn(
        &mut env_halt,
        r#"[5000 sleep "never"] launch 👥 halt pipe-info [status] 🔍"#,
    )
    .await;
    assert!(
        halt_out.contains("halted"),
        "expected cloned handle status to be 'halted' immediately after halt, got: {halt_out}"
    );
}
