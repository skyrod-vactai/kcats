# `kcats` Project & Language Guidelines

When working in this repository or writing `.kcats` programs:

1. **Activate the `kcats` Skill First**:
   * Always read `.agents/skills/kcats/SKILL.md` before writing or modifying `kcats` code. It documents canonical emoji words, stack orientation, combinator invariants, `functional` sandboxing, `authenticate` locks, and anti-patterns.
   * For worked examples by domain (`authentication`, `pipes`, `workflows`, `sandboxing`, `code_organization`, `loops`, `generators`), grep `/home/v/workspace/kcats/corpus/golden_examples.jsonl`.

2. **Compositional Oracle + Linter Workflow**:
   * **Always wrap execution & test commands in `timeout`** (e.g. `timeout 5s` or `timeout 15s`) so an accidental infinite loop or unclosed pipe never hangs:
     * Run snippets: `timeout 5s /home/v/workspace/kcats/target/debug/kcats -p '<program>'`
     * Run unit tests: `timeout 15s cargo test --lib <filter>`
   * **Test 1–5 line pieces in isolation** before composing larger programs or wrapping in `🩹` error handlers (which mask stack/type bugs).
   * **Run the idiom linter (`corpus/lint.kcats`)** on new `.kcats` code and ensure it returns `🔳` (no violations):
     `timeout 5s /home/v/workspace/kcats/target/debug/kcats -p '"<file.kcats>" file-out slurp read "/home/v/workspace/kcats/corpus/lint.kcats" file-out slurp read ▶️'`

3. **Stdlib Cache & `[spec]` Convention**:
   * `build.rs` hashes and caches `src/kcats/stdlib/*.kcats` into `~/.local/share/kcats/cache`. After editing any `src/kcats/stdlib/*.kcats` file, run `touch build.rs && timeout 30s cargo build` so the cached module updates.
   * Module `[spec [[in1 in2 ...] [out1 ...]]]` lists stack inputs and outputs **ToS-first**, and is enforced at runtime.

4. **Literate Org Sync (`org-tanglesync`)**:
   * `src/` and `src/kcats/` are used directly by Cargo, while `kcats.org` and `lexicon.org` mirror them via `:tangle` blocks.
   * Whenever you modify tangled files under `src/` or `src/kcats/`, sync them back into `kcats.org` and `lexicon.org` before committing:
     ```bash
     timeout 30s emacs --batch \
       -L /home/v/.emacs.d/straight/build/org-tanglesync \
       -L /home/v/.emacs.d/straight/build/rust-mode \
       -l org -l rust-mode -l org-tanglesync \
       -l /home/v/workspace/kcats/emacs/kcats-mode.el \
       --eval '(progn
                 (unless (fboundp (quote toml-mode))
                   (defalias (quote toml-mode) (quote conf-toml-mode)))
                 (set-language-environment "UTF-8")
                 (set-default-coding-systems (quote utf-8))
                 (setq org-edit-src-content-indentation 2)
                 (dolist (f (list "kcats.org" "lexicon.org"))
                   (find-file f)
                   (goto-char (point-min))
                   (org-tanglesync-process-buffer-automatic)
                   (save-buffer)))'
     ```

5. **Git & OPSEC Hygiene**:
   * Never run `git add .` or `git add -A`—untracked scratch files and local `scratch.org` edits exist in the workspace. Stage only specific target files.
   * **Pseudonym OPSEC**: Never commit real names, personal domains, residential addresses, local LAN IPs, or private home paths. Verify `git config user.name` and `git config user.email` match the project pseudonym before committing.
