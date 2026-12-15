---
name: "code-review-mode implementation plan"
overview: "Build a Magit-derived Emacs major mode (`code-review-mode`) with Evil keybindings, persistent \"seen\" collapse protection, hunk source line numbers, file/hunk reordering and pinning, pinned-only views, and per-commit/range state persistence across four incremental iterations."
todos:
  - id: "iter-1-mvp"
    content: "Iteration 1 (MVP): Implement code-review-mode derived from magit-diff-mode, Magit launch commands/transient hooks, seen tracking with protected bulk-expand remaps, Evil keybindings, and ERT tests"
    status: completed
  - id: "iter-2-line-numbers"
    content: "Iteration 2 (Line Numbers): Add hunk source file line-number overlays using Magit's parsed from-range/to-range, toggle command, defcustom default, and ERT tests"
    status: completed
  - id: "iter-3-reorder-pin"
    content: "Iteration 3 (Reordering & Pinning): Implement raw diff caching/splitting, file move up/down, file & hunk pinning to top, overlay-filter & separate-buffer pinned-only views, and ERT tests"
    status: completed
  - id: "iter-4-persistence"
    content: "Iteration 4 (Persistence): Implement canonical OID review keys, persistent state storage with LRU pruning, reset command, and ERT round-trip tests"
    status: completed
isProject: false
---

# Code Review Mode Implementation Plan

## Architecture & Dependency Tradeoffs

### Chosen Foundation: Derived Major Mode from `magit-diff-mode`

`code-review-mode` will be a dedicated major mode derived from `magit-diff-mode` (which itself inherits from `magit-mode` and `magit-section-mode`), launched from Magit for a commit range or single commit.

- **Why `magit-diff-mode` over Emacs built-in `diff-mode`**: `diff-mode` lacks a section tree, hierarchical collapse/expand, fringe indicators, Magit transient integration, and Magit commit/range resolution. Reimplementing those from scratch adds substantial maintenance overhead for features Magit already provides.
- **Why `magit-diff-mode` over building directly on `magit-section-mode`**: Building directly on `magit-section-mode` avoids coupling to Magit's diff washer internals, but requires reimplementing git diff parsing, hunk washing, word-level refinement (`magit-diff-refine-hunk`), file/line visiting (`magit-diff-visit-file`), and diff-argument refresh transients (`-U`, `-w`, `-M`, `--color-moved`).
- **Why a derived major mode over a minor mode**: A derived mode isolates custom keybindings, `<remap>` overrides for bulk-expand commands, raw-diff caching/reordering, and pinned-only rendering so normal `magit-status`, `magit-diff`, and `magit-revision` buffers are never affected.
- **Magit coupling mitigation**: `magit-refresh-buffer` automatically dispatches to `<prefix>-refresh-buffer` (`code-review-refresh-buffer`), and `magit-diff-wash-hunk` already parses `@@` ranges into `magit-hunk-section` slots (`:from-range`, `:to-range`, `:combined`). All Magit-internal calls will be isolated behind small adapter functions so upstream Magit changes only touch one place.

### Dependency Analysis

- `**magit` (Required, accepted dependency)**:
  - Positives: Gives section folding, diff washing, hunk ranges, file jumping, commit/range readers, and `transient` UI for free.
  - Negatives: Relies on semi-internal functions (`magit-diff-wash-diffs`, `magit-setup-buffer`) that can occasionally change across major Magit releases.
- `**evil` / `evil-collection` (Optional / soft dependency)**:
  - Positives: First-class modal keybindings via `(with-eval-after-load 'evil ...)` and automatic inheritance of `evil-collection-magit` bindings from `magit-diff-mode-map` / `magit-mode-map`.
  - Negatives: Must set initial state explicitly via `(evil-set-initial-state 'code-review-mode ...)` and bind on Evil states so custom bindings do not get shadowed by `evil-collection-magit`.
- `**git-delta` / `magit-delta` (Not required; optional user opt-in)**:
  - Positives: Rich syntax highlighting and intra-line emphasis; works with `magit-diff-wash-diffs-hook` when `--color-only` is used.
  - Negatives: External binary dependency, slower on large diffs, ANSI overlay conversion via `xterm-color` overrides Magit faces, and `--side-by-side` conflicts with Magit's hunk structure and per-hunk source line numbers. Recommendation: do **not** depend on `magit-delta`; use Magit's built-in diff highlighting and `magit-diff-refine-hunk` by default, while keeping the wash pipeline compatible if the user enables `magit-delta-mode` (without `--side-by-side`).
- **No other third-party dependencies**: Use Emacs 31 built-ins (`cl-lib`, `seq`, `subr-x`, `eieio`, `ert`, and `prin1`/`read` for state persistence).

### Data & Rendering Flow

```mermaid
flowchart TD
    MagitEntry["Magit Entry: commit or range"] --> ResolveKey["Resolve canonical OID key"]
    ResolveKey --> LoadState["Load ReviewState (seen, pinned, fileOrder)"]
    LoadState --> FetchDiff["Fetch or reuse cached raw git diff"]
    FetchDiff --> TransformDiff["Reorder files & pinned items on raw diff blocks"]
    TransformDiff --> WashDiff["Wash via magit-diff-wash-diffs"]
    WashDiff --> ApplyUI["Apply seen collapse + badges, pin badges, line-number overlays, pin-filter overlays"]
    ApplyUI --> BufferReady["code-review-mode buffer"]
    BufferReady -->|"Toggle seen / pin / reorder"| MutateState["Update ReviewState & persist"]
    MutateState -->|"Cached re-render"| TransformDiff
```

---

## Package Layout

All files live in [/home/korkolis/.emacs.d/lisp/code-review-mode](/home/korkolis/.emacs.d/lisp/code-review-mode):

- `code-review-mode.el` — Major mode definition, Magit entry commands, transient integration, Evil keybindings, and bulk-expand `<remap>` wrappers.
- `code-review-diff.el` — Raw diff fetching/caching, splitting diff output into `(preamble . file-blocks)` and hunk sub-blocks, reordering/filtering before washing, and source line-number overlays.
- `code-review-state.el` — `code-review-state` struct (`seen`, `pinned`, `file-order`), canonical commit/range key resolution, and `prin1`/`read` persistence.
- `code-review-mode-tests.el` — `ert` unit tests runnable via `emacs --batch`.

*(Iteration 1 can start with `code-review-mode.el` + `code-review-mode-tests.el`, splitting out `code-review-diff.el` and `code-review-state.el` in Iterations 3–4 once those subsystems are introduced.)*

---

## Iteration Plan

### Iteration 1: MVP — Mode, Magit Launch, Folding, "Seen" Protection, Evil Bindings

**Goal**: Open any commit or commit range from Magit in `code-review-mode`, fold/unfold like Magit, mark files/hunks as seen so bulk-expand skips them, and navigate with Evil keys.

1. **Major mode & Magit launch commands** (`code-review-mode.el`):
   - Define `code-review-mode` derived from `magit-diff-mode` with buffer-local state (`code-review--target`, `code-review--state`, `code-review--raw-diff-cache`).
   - Implement `code-review-refresh-buffer` (auto-invoked by `magit-setup-buffer` and `magit-refresh`) supporting both commit ranges (`git diff`) and single commits (`git show` with commit header/message section).
   - Provide entry commands:
     - `code-review-diff-range` (DWIM from Magit log/branch/region or prompt via `magit-diff-read-range-or-commit`)
     - `code-review-show-commit` (DWIM commit at point in Magit log/status/blame or prompt)
   - Provide an opt-in helper `code-review-setup-magit-integration` that appends suffixes to Magit's `magit-diff` transient (e.g. `R` for review range, `C` for review commit) using `transient-append-suffix`, matching the pattern already in [/home/korkolis/.emacs.d/init.org](/home/korkolis/.emacs.d/init.org).
2. **"Seen" tracking & protected bulk-expand**:
   - Represent section keys canonically: `(file . "<path>")` for `magit-file-section`, and `(hunk "<path>" <from-range> <to-range>)` for `magit-hunk-section`.
   - Command `code-review-toggle-seen` (and region support for multiple sibling sections):
     - Marking seen adds the key to the state's `seen` set, collapses the section (`magit-section-hide`), and attaches a `[seen]` overlay badge + dimmed face on the heading line.
     - Unmarking removes the key, removes the badge, and optionally expands or leaves visibility unchanged (keep collapsed until toggled, or toggle open — keep behavior deterministic and documented).
   - Protect seen sections on bulk expand via `<remap>` in `code-review-mode-map` (zero global advice, works for both Emacs and Evil keys):
     - Remap `magit-section-cycle-global` (`<backtab>`), `magit-section-cycle` (`C-<tab>`), `magit-section-show-children` (`zO`), and `magit-section-show-level-1..4` / `magit-section-show-level-1-all..4-all` (`1..4`, `M-1..4`, `z1..4`, `zr`) to `code-review-*` wrappers that expand non-seen sections while keeping seen files/hunks collapsed.
     - Explicit single-section expand (`TAB`, `za`, `zo`) on a seen section still expands it as requested (without clearing its seen mark unless the user toggles seen).
3. **Evil keybindings**:
   - Guarded with `(with-eval-after-load 'evil ...)`:
     - Set `(evil-set-initial-state 'code-review-mode (if (boundp 'evil-collection-magit-state) evil-collection-magit-state 'normal))`.
     - Inherit standard Magit/Evil navigation (`j`/`k`, `C-j`/`C-k`, `gj`/`gk`, `za`/`zo`/`zc`/`zO`/`zr`/`z1..z4`, `RET`, `gr`).
     - Bind review actions ergonomically (configurable via `code-review-mode-map`):
       - `m` or `s` — `code-review-toggle-seen` (avoid conflicting with Magit/Evil defaults like `s` if staging isn't used; `code-review-mode` is read-only review so `s` for seen, `p` for pin, `P` for pinned-only view, `#` for line numbers, `J`/`K` for move file down/up are clean and conflict-free).
4. **Verification**:
   - ERT tests verifying: seen key generation for files & hunks; marking seen hides section; bulk-expand commands (`cycle-global`, `show-level-4-all`, `show-children`) leave seen sections hidden while expanding unseen sections; explicit `magit-section-toggle` still opens a seen section.
   - Manual check in Emacs launching from `magit-log` and `magit-status` with Evil enabled.

---

### Iteration 2: Source File Line Numbers (Minor Feature)

**Goal**: Display old/new source file line numbers per diff hunk, toggleable on the fly and configurable via `defcustom`.

1. **Configuration & state**:
   - `defcustom code-review-show-line-numbers` (boolean, default `t` or `nil` — default `t` with instant toggle).
   - Buffer-local `code-review--show-line-numbers` initialized from the `defcustom`.
2. **Overlay-based rendering** (`code-review-diff.el`):
   - Walk every `magit-hunk-section` in `magit-root-section`.
   - Read `(oref hunk from-range)` and `(oref hunk to-range)` directly from Magit's already-washed hunk object (skip or handle `:combined` merge hunks gracefully).
   - Track `(old-line new-line)` across each line from `(oref hunk content)` to `(oref hunk end)`:
     - Context line ( ``): display both `old` and `new`, increment both.
     - Deletion (`-`): display `old` and blank `new`, increment `old`.
     - Addition (`+`): display blank `old` and `new`, increment `new`.
     - `\ No newline at end of file`: blank prefix, increment neither.
   - Compute column width dynamically per buffer (or per file) from the maximum line number so columns stay aligned.
   - Attach overlays with `before-string` (propertized with a dedicated `code-review-line-number` face) tagged with property `'code-review-line-number t`. Because buffer text is never mutated, `magit-diff-visit-file`, yanking, and section bounds stay untouched.
3. **Toggle command**:
   - `code-review-toggle-line-numbers` (bound to `#` or `gl`): flips `code-review--show-line-numbers` and either removes all `'code-review-line-number` overlays or re-applies them immediately without re-running git.
4. **Verification**:
   - ERT tests on synthetic hunks (additions, deletions, context, single-line `+1` ranges, `\ No newline` lines) verifying exact old/new numbers and clean overlay removal on toggle.

---

### Iteration 3: File Reordering, Pinning, and Pinned-Only Views (Stretch Goal Pt. 1)

**Goal**: Rearrange file order interactively, pin files or hunks to the top, and view only pinned items either via in-buffer overlay filtering or in a separate buffer.

1. **Raw diff block splitter & cache** (`code-review-diff.el`):
   - Cache the raw git diff text per buffer refresh (`code-review--raw-diff-cache`); only re-invoke `git` on explicit `magit-refresh` (`gr`) or diff-arg change.
   - Parse raw git output into:
     - `preamble` (commit header/stat if present)
     - Ordered list of file blocks: `(file-path raw-header (list of (hunk-key . raw-hunk-text)))`
   - Ordering pipeline before `magit-diff-wash-diffs`:
   1. Pinned files first (in pin order)
   2. Files containing pinned hunks (if not already pinned) — or pinned hunks promoted to the top of their file, with a `defcustom` or deterministic rule: pinned files move to the top of the file list; pinned hunks move to the top of their file's hunks (and their parent file is promoted right after pinned files so pinned hunks are immediately visible at the top).
   3. Remaining files ordered by `file-order` (falling back to git's default order for any unlisted files).

      -washing from the cached raw diff string guarantees all Magit section markers, keymaps, fringe indicators, and line numbers stay 100% consistent and makes reordering instantaneous.
2. **Interactive commands**:
   - `code-review-move-file-up` (`K`) / `code-review-move-file-down` (`J`): swap the current file with its adjacent sibling in `file-order`, re-render from cache, and keep point on the moved file section.
   - `code-review-reorder-files`: optional completing-read / quick move-to-top command if helpful (keep minimal — `move-file-up`/`down` plus optional move-to-index).
   - `code-review-toggle-pin` (`p`): toggles pinned status on the file or hunk at point, displays a `[PINNED]` overlay badge on the heading, re-renders from cache, and follows the section.
3. **Pinned-only view** (configurable via `defcustom code-review-pinned-view-style`):
   - Options: `'overlay` (default) or `'buffer`.
   - Command `code-review-toggle-pinned-only` (`P`):
     - `**'overlay` mode (in-buffer filter)**: Adds `'code-review-pin-filter` to `buffer-invisibility-spec` and places overlays with `(invisible . code-review-pin-filter)` over non-pinned files and non-pinned hunks (leaving pinned files, pinned hunks, and the parent file heading of pinned hunks visible). Does not collide with Magit's `(invisible . t)` folding overlays. Updates mode-line/header-line indicator (`[Pinned Only]`).
     - `**'buffer` mode (separate buffer)**: Opens/refreshes a companion `*code-review-pinned: <target>`* buffer in `code-review-mode` rendered exclusively from the pinned file/hunk blocks, sharing the same `code-review-state` instance so unpinning or marking seen in either buffer stays in sync.
4. **Verification**:
   - ERT tests for raw diff splitting & reassembly (including binary files, renames, new/deleted files, multi-hunk files), file move up/down ordering, pin promotion, and overlay filter visibility vs separate pinned buffer contents.

---

### Iteration 4: Persistent Review State Across Sessions (Stretch Goal Pt. 2)

**Goal**: Automatically remember `seen`, `pinned`, and `file-order` for the same commit or commit range across buffer kills and Emacs restarts.

1. **Canonical identity & storage** (`code-review-state.el`):
   - `defcustom code-review-state-file` defaulting to `(expand-file-name "etc/code-review-state.eld" user-emacs-directory)` (matching the existing `etc/savehist` layout in [/home/korkolis/.emacs.d/init.org](/home/korkolis/.emacs.d/init.org)).
   - `defcustom code-review-state-max-entries` (e.g. `200`, LRU eviction by last-accessed timestamp so the file never grows unbounded).
   - Canonical review key:
     - Repo identifier: `(magit-git-dir)` normalized via `abbreviate-file-name`.
     - Single commit: `(repo commit "<full-40-char-oid>")`.
     - Range `A..B` or `A...B`: `(repo range "<oid-a>" "<oid-b>" "<op>")` resolved via `magit-rev-parse` so branch name aliases resolve to the exact same commits, while rebased commits naturally get a fresh state.
   - Serialization: store an alist/hash of `(review-key . (:seen ... :pinned ... :file-order ... :updated-at ...))` using `prin1` with atomic temp-file write (`write-region` + `rename-file`) to avoid corruption.
2. **Lifecycle hooks & management**:
   - Load state lazily when opening a `code-review-mode` buffer; auto-save on state mutations (debounced or immediate lightweight write) and on `kill-buffer-hook`.
   - Command `code-review-reset-state`: clears saved state for the current commit/range and refreshes the buffer.
3. **Verification**:
   - ERT tests for round-trip serialization/deserialization to a temp file, canonical key equivalence across refs pointing to the same OID, LRU pruning, and state restoration when reopening the same commit/range.

---

## Integration Example (Post-MVP)

Once Iteration 1 is implemented, enabling it in [/home/korkolis/.emacs.d/init.org](/home/korkolis/.emacs.d/init.org) will look like:

```elisp
(use-package code-review-mode
  :load-path "lisp/code-review-mode"
  :after magit
  :custom
  (code-review-show-line-numbers t)
  (code-review-pinned-view-style 'overlay)
  :config
  (code-review-setup-magit-integration))
```
