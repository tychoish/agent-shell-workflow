;;; agent-shell-workflow-utils.el --- Shared workflow utilities -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Keywords: tools, agent-shell
;; Version: 0.1.0
;; URL: https://github.com/tychoish/agent-shell-workflow

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Shared utilities for built-in workflow modules.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'magit-git)

;; Shared shell and git utilities
(defconst agent-shell-workflow-library--fix-ci-instructions
  "## Repair contract
1. Match the artifacts to the requested repository, branch and run. Skip passing
   repositories. If no failing run matches or the cause is ambiguous, use an
   available `ask_question`, `AskUserQuestion`, or `request_user_input` tool to
   resolve the target. Do not silently choose a different run.
2. Read the index and failing job metadata first, then search relevant log
   excerpts. Do NOT read the entire log file into context; start with the last
   150-200 lines when useful. Fetch independent repositories in parallel only
   when supported; keep dependent repairs and validation ordered.
3. Write a concise fix plan at `plan_file` (one linked unified plan for a group):
   root cause, per-repository changes, regression test and validation. Identify
   a concrete way to prevent this class of bug recurring: a validation rule,
   architectural correction, test, or process change. Implement the prevention
   in scope; record any larger follow-up with an owner/next action and rationale.
4. Present the proposed plan through `ask_question`, `AskUserQuestion`, or
   `request_user_input` and wait for confirmation before editing source. Reuse
   explicit approval already given for this plan. Keep the question pending;
   continue independent investigation while waiting. Do not end the turn with
   a prose confirmation request. If no question tool exists, report that
   limitation and ask in prose; never treat silence as approval.
5. Preserve unrelated edits. Keep the plan/tracker current as work starts,
   succeeds or blocks. Add a regression test that fails before the repair when
   feasible, implement the fix and prevention, then run focused validation.
6. After initial validation passes, update the tracker with evidence and commit
   only the validated repair files in each repository using Conventional
   Commits. Inspect the staged diff and exclude unrelated or generated artifacts.
   Run any mandatory pre-commit gate before committing; a failed or unavailable
   check remains a recorded blocker, never a claimed pass. Do not ask again for
   permission to commit this approved repair. Keep refactoring commits separate.
7. Run the required full validation after the final edit (`elisp_validate` on
   builder for Elisp); record results, prevention and commit IDs in the tracker
   and final response. Commit any validated follow-up changes as well. NEVER
   PUSH: leave all commits local, including in a multi-package release loop."
  "Shared confirmation, validation and commit contract for CI repair agents.")

(defun agent-shell-workflow-library--shell (&rest args)
  "Run ARGS as a shell command in `default-directory` and return its output.
Trailing newline is trimmed.  Errors are captured inline in the result
rather than signaled, so a pre-op can surface tool failures to the agent
instead of aborting the workflow."
  (string-trim
   (with-output-to-string
     (with-current-buffer standard-output
       (apply #'call-process (car args) nil t nil (cdr args))))))

(defun agent-shell-workflow-library--git-output (&rest args)
  "Run Git with ARGS using Magit and return its trimmed output."
  (string-trim (or (apply #'magit-git-output args) "")))

(defun agent-shell-workflow-library--diff-summary (args &optional max-lines)
  "Return git diff for ARGS, truncating to `--stat` if lines exceed MAX-LINES.
MAX-LINES defaults to 5.  When diff has <= MAX-LINES lines, returns full diff.
When diff exceeds MAX-LINES lines, returns `git diff --stat` output with
a note."
  (let* ((limit (or max-lines 5))
         (full-diff (apply #'agent-shell-workflow-library--git-output (append '("diff") args)))
         (trimmed (string-trim full-diff)))
    (if (string-empty-p trimmed)
        "(no changes)"
      (let ((lines (split-string trimmed "\n" t)))
        (if (<= (length lines) limit)
            trimmed
          (let* ((stat (apply #'agent-shell-workflow-library--git-output (append '("diff" "--stat") args)))
                 (trimmed-stat (string-trim (or stat ""))))
            (if (not (string-empty-p trimmed-stat))
                (format "%s\n(Diff exceeds %d lines — run `git diff%s` to view full diff)"
                        trimmed-stat limit
                        (if args (concat " " (mapconcat #'identity args " ")) ""))
              (format "%s\n...\n(Truncated — run `git diff` to view full diff)"
                      (mapconcat #'identity (seq-take lines limit) "\n")))))))))

(defun agent-shell-workflow-library--gather (ctx pairs)
  "Populate CTX with the output of each shell command in PAIRS.
PAIRS is a list of (CTX-KEY COMMAND ARG...) entries; each COMMAND is run
via `agent-shell-workflow-library--shell` and stored under CTX-KEY."
  (dolist (pair pairs ctx)
    (plist-put ctx (car pair) (apply #'agent-shell-workflow-library--shell (cdr pair)))))

(declare-function agent-shell-workflow-resolve-repo-group "agent-shell-workflow")

;; Shared repository group and git helpers
(defun agent-shell-workflow-library--resolve-group-repos (ctx)
  "Resolve repository paths for a group workflow from CTX.
Checks `:group' in `:args', then `:repos' in CTX, then `:context-dir'."
  (let ((group (plist-get (plist-get ctx :args) :group)))
    (cond
     ((and group (not (equal group "")))
      (agent-shell-workflow-resolve-repo-group
       (if (stringp group) (intern group) group)))
     ((plist-get ctx :repos)
      (plist-get ctx :repos))
     (t
      (list (or (plist-get ctx :context-dir) default-directory))))))

(defun agent-shell-workflow-library--git-dirty-p (status diff)
  "Return non-nil when Git STATUS or DIFF shows uncommitted changes."
  (not (and (or (null status)
                (string-empty-p (string-trim status))
                (equal status "(clean)"))
            (or (null diff)
                (string-empty-p (string-trim diff))
                (equal diff "(no diff)")))))

;; Local filesystem helpers for prompt artifacts
(defun agent-shell-workflow-library--project-root ()
  "Return the root directory of the current project or repository."
  (file-name-as-directory
   (expand-file-name
    (or (ignore-errors (vc-root-dir))
        (ignore-errors (locate-dominating-file default-directory ".git"))
        default-directory))))

(defun agent-shell-workflow-library--write-file (file-path content)
  "Write CONTENT string to FILE-PATH, creating parent directories as needed."
  (let ((dir (file-name-directory file-path))
        (text (or content "")))
    (when (and dir (not (file-directory-p dir)))
      (make-directory dir t))
    (with-temp-file file-path
      (insert text))))

(provide 'agent-shell-workflow-utils)
;;; agent-shell-workflow-utils.el ends here
