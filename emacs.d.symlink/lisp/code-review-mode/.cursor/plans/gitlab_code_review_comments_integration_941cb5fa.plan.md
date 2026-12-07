---
name: "GitLab code review comments integration"
overview: "Integrate GitLab MR code review comments into `code-review-mode` via the `glab` CLI behind a forge-agnostic provider interface, rendering inline diff threads without breaking Magit hunk navigation, with later iterations adding interactive replies/comments/resolution and a GitHub (`gh`) provider."
todos:
  - id: "forge-iter-1-glab-read"
    content: "Iteration 1 (Forge & glab Read): Implement code-review-forge.el provider interface/structs, async runner, multi-page JSON parser, code-review-forge-gitlab.el read endpoints via glab api, and ERT fixture tests"
    status: completed
  - id: "forge-iter-2-display"
    content: "Iteration 2 (Inline Display & MR Launcher): Extract shared hunk line walker, render inline after-string comment overlays + general/outdated magit-sections, add code-review-open-mr, comment nav/toggles, and ERT tests"
    status: completed
  - id: "forge-iter-3-interact"
    content: "Iteration 3 (Interactive Comments): Add code-review-comment-mode composer, glab api JSON write endpoints (new inline comment, reply, general note, resolve/unresolve), keybindings, and ERT tests"
    status: pending
  - id: "forge-iter-4-github"
    content: "Iteration 4 (GitHub gh Provider): Implement code-review-forge-github.el via gh api for the same provider interface with remote auto-detection and ERT tests"
    status: pending
isProject: false
---

# GitLab & Forge Code Review Comments Integration Plan

## Background & Architecture

### Why Not `magit` / `forge`?

- Plain `magit` has no GitHub/GitLab API integration.
- `forge` (Magit's companion package) handles PR/MR listing and **top-level** conversation comments, but does **not** fetch, display, reply to, or resolve **inline diff-line code review threads**.
- Building a small forge layer inside `code-review-mode` using `glab` gives full inline diff comment support with zero new Emacs package dependencies and reuses existing `glab auth login` credentials and self-hosted GitLab host configuration.

### Transport & Dependency Tradeoffs (`glab` CLI)

- **Positives**:
  - Zero Emacs package dependencies (uses built-in `make-process` + `json-parse-buffer`).
  - Reuses `glab` authentication, corporate/self-hosted GitLab instances (`~/.config/glab-cli/config.yml`), TLS settings, and `:fullpath` project encoding automatically.
  - `--paginate` handles multi-page API responses without manual `Link`-header pagination.
- **Negatives & Mitigations**:
  - External binary requirement: check `(executable-find code-review-glab-executable)` and surface actionable `user-error` messages when missing or unauthenticated.
  - Subprocess latency (~100–300ms): invoke `glab` **asynchronously** via `make-process` and cache discussions per buffer, updating overlays once the process completes so opening diffs stays instant.
  - `glab api --paginate` concatenates multiple JSON arrays (`[...][...]`): parse in a loop with `json-parse-buffer` until `eobp` and merge arrays so multi-page discussions never fail JSON parsing.

### Rendering Strategy: Why Hybrid Overlays + Sections

- **Inline diff comments -> `after-string` overlays anchored to the exact diff line**:
  - Magit's `magit-diff-visit-file` computes target line offsets by counting buffer lines inside each `magit-hunk-section`. Inserting real comment text lines inside a hunk would shift line offsets and break `RET` file jumping, `magit-delta`, and our line-number overlays.
  - Using `after-string` overlays anchored via the same `(old-line new-line)` hunk walker in [/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el) keeps all Magit hunk math, line numbers, folding, and `seen`/`pin` state 100% intact.
- **General MR comments & outdated/unmatched diff threads -> collapsible `magit-section`s**:
  - Placed outside diff file sections (at the top of the review buffer for general MR discussion, and an optional collapsed section for outdated/unmatched threads), so they are natively foldable with `TAB`/`za` and cursor-navigable for copying text.

### Architecture & Data Flow

```mermaid
flowchart TD
    UserAction["Open MR or Fetch Comments"] --> ForgeAPI["code-review-forge.el (Provider Interface)"]
    ForgeAPI --> GitLabProvider["code-review-forge-gitlab.el (async glab api)"]
    ForgeAPI -.->|"Future Iteration 4"| GitHubProvider["code-review-forge-github.el (gh api)"]
    GitLabProvider --> Normalize["Normalize to MR, Thread, Note structs"]
    Normalize --> BufferCache["Cache threads on code-review-mode buffer"]
    BufferCache --> MatchLines["Match diff threads via hunk old/new line walker"]
    MatchLines -->|"Matched diff line"| InlineOverlays["Render after-string overlays on hunk lines"]
    MatchLines -->|"General or outdated"| CommentSections["Render collapsible magit-sections"]
    InlineOverlays -->|"Reply / New / Resolve"| ComposeUI["code-review-comment-mode composer"]
    ComposeUI -->|"POST / PUT via glab api"| GitLabProvider
```

---

## Package Layout

New modules in [/home/korkolis/.emacs.d/lisp/code-review-mode](/home/korkolis/.emacs.d/lisp/code-review-mode):

- `code-review-forge.el` — Provider-agnostic structs (`code-review-mr`, `code-review-thread`, `code-review-note`), provider dispatch (`cl-defgeneric`), async process helper, and multi-array JSON parser.
- `code-review-forge-gitlab.el` — GitLab provider backed by `glab api` (MR listing, MR discovery by branch/commit, discussion fetching, and write operations).
- `code-review-comments.el` — Hunk line matcher, inline `after-string` thread overlay renderer, general/outdated `magit-section` inserters, comment navigation/toggles, and the `code-review-comment-mode` composer buffer.
- `code-review-forge-github.el` *(Iteration 4)* — GitHub provider backed by `gh api` implementing the same `code-review-forge` generics.
- Updates to [/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode.el), [/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el), and [/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode-tests.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode-tests.el).

---

## Iteration Plan

### Iteration 1: Forge Abstraction & `glab` Read Backend

**Goal**: Fetch and normalize GitLab MR metadata and discussion threads asynchronously via `glab api` behind a provider interface ready for GitHub later.

1. **Provider interface & normalized structs** (`code-review-forge.el`):
   - `defcustom code-review-glab-executable` (default `"glab"`).
   - `defcustom code-review-show-system-notes` (default `nil`, hides noisy GitLab system notes like `"added 1 commit"`).
   - Structs:
     - `code-review-mr`: `id`, `title`, `author`, `state`, `source-branch`, `target-branch`, `base-sha`, `start-sha`, `head-sha`, `web-url`, `provider`.
     - `code-review-thread`: `id`, `kind` (`'inline` or `'general`), `old-path`, `new-path`, `old-line`, `new-line`, `outdated-p`, `resolvable-p`, `resolved-p`, `notes`, `position`.
     - `code-review-note`: `id`, `author`, `body`, `created-at`, `updated-at`, `system-p`.
   - Async process runner (`code-review-forge--run-async`) using `make-process` with stdout/stderr separation and callback `(callback result error)`.
   - JSON parser (`code-review-forge--parse-json-pages`) handling concatenated JSON arrays from `glab api --paginate`.
   - Provider detection from git remote (`code-review-forge-detect-provider`), defaulting to `'gitlab` when `glab` is configured or remote matches GitLab/self-hosted host.
2. **GitLab `glab` read adapter** (`code-review-forge-gitlab.el`):
   - `list-mrs`: `glab api "projects/:fullpath/merge_requests?state=opened&per_page=50"`.
   - `get-mr`: `glab api "projects/:fullpath/merge_requests/<iid>"` (provides `diff_refs.{base_sha,start_sha,head_sha}` needed for exact MR diff range and inline comment posting).
   - `find-mr-for-branch`: `glab api "projects/:fullpath/merge_requests?state=opened&source_branch=<branch>"`.
   - `find-mr-for-commit`: `glab api "projects/:fullpath/repository/commits/<sha>/merge_requests"`.
   - `fetch-discussions`: `glab api --paginate "projects/:fullpath/merge_requests/<iid>/discussions?per_page=100"`, normalizing each discussion's `notes[0].position` (`old_path`, `new_path`, `old_line`, `new_line`, `position_type`) into `code-review-thread` structs.
3. **Verification**:
   - ERT unit tests using recorded GitLab JSON fixtures: multi-page concatenated JSON parsing, inline diff threads (added, deleted, context lines), general discussions, system-note filtering, and graceful errors when `glab` is missing or exits non-zero.

---

### Iteration 2: Inline Diff Comments, General Sections & MR Launcher

**Goal**: Open a GitLab MR directly in `code-review-mode` (or fetch MR comments inside an existing review buffer) and view all inline comments anchored to their exact diff lines.

1. **Shared hunk line-walker** ([/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-diff.el)):
   - Extract a reusable `code-review-diff-walk-hunk-lines` helper (shared with `code-review-diff-apply-line-numbers`) yielding `(file-path old-line new-line line-type bol eol)` for every diff line so line numbers and inline comment anchoring use identical line math.
2. **Comment rendering** (`code-review-comments.el`):
   - Match each `'inline` `code-review-thread` against walked hunk lines:
     - Addition (`+`): match `new-path` + `new-line` (when `old-line` is nil).
     - Deletion (`-`): match `old-path` + `old-line` (when `new-line` is nil).
     - Context (` `): match `new-path`/`old-path` + `old-line` and/or `new-line`.
   - Render matched threads as styled `after-string` overlays on the line's `eol` (tagged with `'code-review-comment t`), cleanly cleared on refresh via `(remove-overlays nil nil 'code-review-comment t)`:
     - Displays visual box/border prefix, `@author`, timestamp, `[resolved]` badge if resolved, and indented reply chain.
     - `defcustom code-review-show-resolved-comments` (choices: `'collapsed` default showing a 1-line summary, `'expanded`, or `'hidden`).
     - `defcustom code-review-show-comments` (boolean, default `t`).
   - Render unmatched/outdated inline threads and `'general` MR discussions as collapsible `magit-section`s at the top of the review buffer (`MR Discussion` / `Outdated Comments`) so no comments are silently dropped.
   - Re-apply comment overlays automatically after `J`/`K` reorder, `p` pin, `#` line numbers, and `P` pinned-only toggles without re-fetching from `glab`.
3. **Entry commands, navigation & Evil bindings** ([/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode.el](/home/korkolis/.emacs.d/lisp/code-review-mode/code-review-mode.el)):
   - `code-review-open-mr`: prompts for an open MR (via `completing-read`, defaulting to current branch's MR if one exists), verifies `base_sha`/`head_sha` exist locally (offering to run `git fetch` if missing), opens `code-review-mode` on `base_sha..head_sha`, and asynchronously fetches & displays discussions.
   - Add `"M"` (`"Review MR"`) to `magit-diff` transient inside `code-review-setup-magit-integration`.
   - `code-review-fetch-comments`: fetches/refreshes MR discussions inside any active `code-review-mode` buffer (matching current MR, commit SHA, or branch).
   - Navigation & display toggles (both `code-review-mode-map` and Evil normal/motion states):
     - `]c` / `[c` — jump to next / previous commented diff line
     - `ct` — `code-review-toggle-comments` (show/hide inline comment overlays)
     - `cR` — `code-review-toggle-resolved-comments` (cycle collapsed/expanded/hidden)
     - `cf` — `code-review-fetch-comments` (refresh from GitLab)
4. **Verification**:
   - ERT tests verifying inline comment overlays attach to exact `+`, `-`, and context lines; unmatched/outdated threads land in the Outdated section; general comments land in the MR Discussion section; overlays clear cleanly on refresh/reuse and survive `K`/`J`/`p`/`#` re-renders; `]c`/`[c` jump accurately.

---

### Iteration 3: Interactive Commenting, Replies & Thread Resolution

**Goal**: Reply to threads, add new inline diff comments, post general MR comments, and resolve/unresolve threads directly from `code-review-mode`.

1. **Comment composer buffer** (`code-review-comments.el`):
   - Define `code-review-comment-mode` (derived from `text-mode` / `markdown-mode` if available) opened in a small split window (`display-buffer-at-bottom`):
     - Header line showing target context (e.g., `Reply to @alice on foo.rb:42`, or `New comment on foo.rb:42`).
     - `C-c C-c` submits via async `glab api` call and refreshes comments; `C-c C-k` cancels.
2. **GitLab write endpoints** (`code-review-forge-gitlab.el`):
   - **Reply to thread**: `glab api -X POST "projects/:fullpath/merge_requests/<iid>/discussions/<discussion_id>/notes" -f "body=..."`.
   - **New inline diff comment**: `glab api -X POST "projects/:fullpath/merge_requests/<iid>/discussions"` passing `body`, `position[position_type]=text`, `position[base_sha]`, `position[start_sha]`, `position[head_sha]`, `position[old_path]`, `position[new_path]`, and `position[old_line]` / `position[new_line]` (computed from the exact diff line at point!).
   - **New general MR comment**: `glab api -X POST "projects/:fullpath/merge_requests/<iid>/notes" -f "body=..."`.
   - **Resolve / unresolve thread**: `glab api -X PUT "projects/:fullpath/merge_requests/<iid>/discussions/<discussion_id>" -F "resolved=true|false"`.
   - **Edit / delete note**: `PUT` / `DELETE` on `.../discussions/<discussion_id>/notes/<note_id>`.
   - Pass `body` safely via stdin / `--input` JSON payload (`glab api --input -`) rather than `-f body=...` CLI args so multi-line markdown, backticks, quotes, and leading `@`/`=` characters never get mangled by shell/flag parsing!
3. **Interactive commands & Evil bindings**:
   - `cn` — `code-review-comment-new` (new inline comment at diff line, or general comment if outside diff hunks)
   - `cr` — `code-review-comment-reply` (reply to thread on current line or comment section; prompts via `completing-read` if a line has multiple threads)
   - `cx` — `code-review-comment-toggle-resolve` (resolve/unresolve thread at point)
   - `co` — `code-review-comment-inspect` (open full thread in a dedicated read-only buffer for easy reading/yanking of code suggestions)
4. **Verification**:
   - ERT tests verifying JSON payload generation for added/deleted/context inline comments, replies, thread resolution, and composer submit/cancel lifecycle (mocking `code-review-forge--run-async`).

---

### Iteration 4: GitHub (`gh`) Provider Expansion

**Goal**: Support GitHub PR review comments with the same UI and keybindings once `gh` support is desired.

1. **GitHub `gh` adapter** (`code-review-forge-github.el`):
   - Implement the `code-review-forge` generics using `gh api`:
     - PR listing (`gh api repos/{owner}/{repo}/pulls`), review threads via `gh api graphql` (for `isResolved`, `isOutdated`, `path`, `line`, `originalLine`, `diffSide`, and nested `comments`), plus reply, inline comment, and `resolveReviewThread`/`unresolveReviewThread` mutations.
   - Auto-select provider in `code-review-forge-detect-provider` based on git remote host (`github.com` vs GitLab host).
2. **Verification**:
   - ERT tests with mocked GitHub GraphQL/REST fixtures confirming identical normalized `code-review-thread` output and overlay placement.
