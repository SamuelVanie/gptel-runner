# gptel-runner guide

For installation, see the [README](../README.md#installation).

## Using the dashboard

Use `M-x gptel-runner-show-dashboard` and press `RET` on a running agent
to open its chat or review pending tools. Press `? S` to steer that agent.
On a successful run or its last step, `RET` opens the final text result
when available. Press `? v` on a node to open the full chat and `? m` on
a run to see handoffs, questions, and replies.
From a chat, `M-x gptel-runner-visit-node-chat` switches nodes.
For a named workflow, `M-x gptel-runner-save-session` saves the whole run,
including node chats and their child transcripts. After restarting Emacs,
load the workflow definition and use `M-x gptel-runner-open-session` to
choose it by workflow, date, or goal. The runner dashboard manages the
session and its conversations together.

Run rows show the workspace project and goal. Hover over the project for
the full directory. A folded run still counts each waiting review, tool
approval and question batch. Press `RET` to visit the first decision.
With Atelier loaded, `M-x gptel-ui-next-decision` includes these same
requests alongside other chats. Reading a request leaves it pending.

### Inspecting a step and its publications

These commands work on both local and background dashboard rows.

| Menu | Command | What opens |
| --- | --- | --- |
| `? G` | `gptel-runner-show-step-in-graph` | The selected call in a graph for just this run |
| `? A` | `gptel-runner-open-artifact` | A read-only publication, using native image and PDF modes where available |
| `? D` | `gptel-runner-compare-artifacts` | Two text publications in Ediff |
| `? B` | `gptel-runner-preview-artifact` | A separate Canvas for one image or self-contained HTML file |

Use the graph command from a node chat, a background worker panel or a
call row. It opens a new view on that exact call, including its repeat
iteration and worker epoch. It leaves existing tabs in place. The graph
and preview commands respect `gptel-canvas-display`. Use `C-u M-x` before
either command to request WebKit beside the current window.

Choose a publication name first. If it has several versions, press
`RET` to take the latest or choose a specific copy. Ediff defaults to
the latest two versions. In an opened publication or an Ediff input,
`C-c C-j` selects the producing call on the dashboard and `C-c C-v`
shows it in the graph. If the file is already open outside Runner or
has unsaved changes, native open leaves that buffer alone and reports
its name. All views reject symbolic links inside the publication store.

New snapshots preserve the identity, iteration and timing of Elisp
steps that published files. Reopening a snapshot restores these as
read-only history, without running the steps or saving their callbacks.
Older snapshots and manual publications may lack the exact producer.
Those publications remain available for viewing and comparison, with
no return link to a different call.

Visual preview accepts PNG, JPEG, GIF, WebP, SVG and UTF-8 HTML up to
1500 KiB. Zoom works in the viewer. Published HTML runs in a sandbox
with scripts disabled, so pages that need JavaScript may be incomplete.
The unsaved viewer receives only the selected file. **Show step in Emacs**
can return to its recorded producer. The viewer has no chat, filesystem
or general Runner actions. Use `M-x gptel-canvas-stop` to close access.

### Browser dashboard

`M-x gptel-runner-show-canvas` opens a standalone dashboard connected to
this Emacs session. Add the [gptel-agent](https://github.com/SamuelVanie/gptel-agent)
checkout to `load-path` for its local browser host. The host needs Emacs with
GnuTLS support. The browser view works independently of Emacs's native
canvas image support and Agent's chat tools.

```elisp
(add-to-list 'load-path "/path/to/gptel-runner")
(add-to-list 'load-path "/path/to/gptel-agent")
(require 'gptel-runner)
;; Optional on graphical Emacs builds with WebKit
;; (setq gptel-canvas-display 'xwidget)  ; Default is 'browser
```

When packaging these projects, keep `gptel-runner-canvas.html` and
`gptel-runner-artifact.html` alongside the Runner Lisp files. Preserve
`gptel-canvas.el`, `gptel-canvas-http.el`
and `canvas/host.html` in the Agent installation. To try the dashboard
without a model, load [examples/browser-dashboard.el](../examples/browser-dashboard.el)
and run `M-x gptel-runner-example-browser-dashboard`.

To preview changes from two sibling checkouts before rebuilding your
installed packages, run this from the Runner checkout. Leave that Emacs
open while using its browser tab.

```sh
emacs -Q --eval '(setq load-prefer-newer t)' \
  -L "$PWD" -L "$PWD/../gptel-agent" \
  -l "$PWD/examples/browser-dashboard.el" -f gptel-runner-example-browser-dashboard
```

![Two simultaneous runs with the selected pipeline at its review step](media/browser-active-runs.png)

Select a run in the sidebar, then a step in its graph. The graph includes
pending and skipped branches. Progress counts the selected branches and
lists skipped steps separately. The graph scrolls to the newly selected
step when it falls outside the visible area. Older background runs with no saved graph
show observed calls in time order. Repeated steps follow the current call
by default. Use the **Follow current step** menu in the inspector to pin
an earlier call.
The graph continues to show live progress while you read the older result.
Use **Final result** for the last call's output on a successful run,
**Latest output** for other states and **Artifacts** to inspect
published files, including earlier versions. **Show producing step** returns
to the call that published the selected file. Text fields show up to 16,384
characters and artifact previews read up to 32 KiB. Open larger records,
binary artifacts, chats and pending approvals in Emacs.
Narrow or short windows start with the graph collapsed. Toggle **Show
graph** and **Hide graph** as you resize the window.

On the **Step** tab, **Queue instruction** steers a running gptel agent
at its next model request, after pending tools and approvals. Use **Edit**
or **Cancel** while the instruction is still pending. For a paused agent
awaiting review, use **Send feedback**. Each send, edit and cancellation
requires confirmation in Emacs. Drafts stay in this tab while you switch
steps. Reloading the tab discards unsent drafts. In Emacs use `? S` to
steer and `? E` to edit or remove a pending instruction.

**Review changes** asks in Emacs before showing the **Current workspace** Git
diff against HEAD under the step's local workspace. This includes
pre-existing edits and omits untracked files. It is a live workspace
preview, even for an old run. Use **Refresh changes** to fetch it again.
On steps accepting instructions, **Comment** adds a file and hunk
reference to the draft for you to edit before sending. Comments use the
destination path for additions and changes and the original path for
deletions. The preview shows up to 65,536 characters. These actions belong to the dedicated
Runner dashboard. Connecting a generated app to Runner does not add them.

Open two tabs to inspect different runs side by side. Each tab keeps its
own selection. When an attached agent requests a view change, the active
tab receives the request. Turn on **Follow agent** in another tab to
mirror the agent's selections there too. Selecting a run, step, panel or
job yourself turns off following in that tab.

On background steps, **Worker controls** or **Review in Emacs** opens the
live worker panel. For a step waiting for feedback, use **Send feedback**
or **Accept response** there. **Open local copy** opens a separate chat
in Emacs. Replies in that copy stay local.

![Parallel research branches feeding four review steps and a final release brief](media/browser-dashboard.png)

Use **Run now** to start a saved job with its saved inputs and permissions.
To offer **Run workflow** for a registered local workflow, list its symbol
and the input keys it accepts. For example, a workflow named
`implement-ticket` could accept a ticket ID and a title.

```elisp
(setq gptel-runner-canvas-workflows '((implement-ticket ticket title)))
```

Each workflow launch takes a goal and named string inputs. Only list
trusted workflows that handle untrusted input safely. The launch form
shows the workspace and whether the workflow declares writes.
Open the dashboard from a project buffer or use
`C-u M-x gptel-runner-show-canvas` to choose a directory. The new tab
defaults to that directory. Existing tabs keep their selection. The
workspace menu only offers directories opened in Emacs during this
dashboard session. An absolute workflow workspace overrides that choice.
Relative workspaces resolve against the selected directory.
The launch restores normal tool confirmations. Launch, pause, resume,
retry and opening artifact files require confirmation in Emacs. Background
commands show receipts below the run title. **Queued** and **Processing**
mean the worker has yet to confirm the outcome. **Applied** confirms the
action. For steering, this means the worker accepted the instruction
into its queue. **Rejected** shows the reason. For **Indeterminate**, check the
worker before retrying because the action may already have taken effect.

The browser keeps a submitted instruction or feedback copy with its receipt
in this tab until the worker applies it, you restore it, or you discard the
copy. On rejection, return to that step and use **Restore** to fill an
empty draft. Restoring an edit requires the original queued message.
If you already typed something else, use **Copy**. For uncertain outcomes
the dashboard offers copying and never automatically resends. If the
clipboard is unavailable, copy the selected text from the dialog. Reloading
the tab clears these copies.

The dashboard shows recent receipts for actions in this tab. The Emacs
worker menu keeps the complete history under `? h`. Failed launches and
worker errors appear under **History** with their recorded reason.

To let an agent work on this dashboard with you, enable canvas tools in a
gptel chat and run `M-x gptel-agent-canvas-attach-runner` there. For a
separate generated app, use `M-x gptel-agent-canvas-connect-runner`.
A connected generated app keeps its original launch directory.
A grant exposes all visible runs, saved jobs, prompts, results and
published artifacts. Keep the local URL private. Closing a tab leaves
the app available. Use `M-x gptel-canvas-stop` to revoke its URL and
actions while the pipelines keep running.

## Optional setup

Opinionated structured-review helpers are separate and optional:

```elisp
(require 'gptel-runner-review)
```

### A more readable chat view

The optional **Atelier** chat presentation lives in the separate
[gptel-ui project](https://github.com/SamuelVanie/gptel-ui). It works with ordinary gptel,
runner, and discussion conversations. Add both repositories to `load-path`:

```elisp
(add-to-list 'load-path "/path/to/gptel-runner")
(add-to-list 'load-path "/path/to/gptel-ui")
(require 'gptel-runner)
(require 'gptel-ui)
(gptel-ui-global-mode 1)
```

`gptel-ui` owns the speaker labels, code panels, tables, links, source view,
and related customization. Its compatibility loaders support the previous
`gptel-runner-chat-*` commands and settings once it is on `load-path`.
Jobs, pipelines, and their dashboards remain in this project.

## Registering agents

Define a preset with gptel, then register it as a pipeline agent. For example,
the following reviewer uses only gptel and Runner.

```elisp
(require 'gptel)
(require 'gptel-runner)
(gptel-make-preset 'runner-reviewer :system "Review the supplied changes.")
(gptel-runner-register-agent 'reviewer :preset 'runner-reviewer)
```

Agents can also declare workspace access and a parser for structured results.

```elisp
(gptel-runner-register-agent
 'implementer :preset 'runner-implementer :workspace-mode 'write)
(gptel-runner-register-agent
 'reviewer :preset 'runner-reviewer :workspace-mode 'read
 :parser #'gptel-runner-parse-review :schema gptel-runner-review-schema)
```

See [examples/three-stage-handoff.el](../examples/three-stage-handoff.el) for a
researcher, planner, and implementer that exchange messages and pause for
human approval of the plan. The
[natural-language review loop](../examples/natural-language-review-loop.el)
shows implementer and reviewer nodes communicating through a minimal file
without `gptel-runner-review`.  The
[dual-review loop](../examples/dual-review-loop.el) demonstrates a writer followed
by two parallel independent reviewers, strict verdict parsing, automatic
one-shot output repair, bounded revisions, and stall detection.  The
[structured implementation/review](../examples/implement-review.el) and
[parallel design](../examples/parallel-design.el) examples demonstrate the
optional schema helpers and fan-out/synthesis workflows.

Use `:progress-key #'gptel-runner-review-diff-progress-key` on a repeat to
count both the normalized review and Git changes as progress. It checks the
whole worktree containing the run workspace and each distinct worktree used
by a configured agent or Elisp workspace override. It detects new commits,
staged changes, and edits to tracked or non-ignored untracked files. For
submodules, the parent tracks the checked-out commit and Git's dirty flags.
Configure the submodule as a workspace to track successive file edits within
it. When no Git worktree is available, the review alone determines progress.

## Core API

Workflows are data, built with `gptel-runner-agent-step`, `gptel-runner-elisp-step`,
`gptel-runner-sequence`, `gptel-runner-branch`,
`gptel-runner-repeat-until`, `gptel-runner-parallel`, and `gptel-runner-try`.
Define one with
`gptel-runner-defworkflow`, then start it:

```elisp
(gptel-runner-start 'implement-review
 :goal "Add status-aware retries"
 :workspace (project-root (project-current t))
 :allow-writes t
 :callback (lambda (run) (message "Run: %s" (gptel-runner-run-state run))))
```

Agent calls execute asynchronously; Elisp steps can run synchronously or use
the native async contract below.  The run's callback runs exactly once.
Use `gptel-runner-get` and `gptel-runner-put` for structured run-local values,
`gptel-runner-iteration` for repeat counts, and
`gptel-runner-show-dashboard` to inspect live and completed runs.

### Handing work to the next agent

Use a model that supports tool calls. The gptel driver adds the applicable
workflow tools to each agent request. Each takes a single non-empty string
and must be the only tool call in that response.

| Tool | What happens |
| --- | --- |
| `RunnerHandoff(message)` | Submit the node's result. The next agent in the sequence receives the accepted message in its chat. On the final agent, this submits the final result. |
| `RunnerAskPrevious(question)` | Ask the preceding agent a question in its existing chat. That agent uses `RunnerHandoff` to reply. The requesting agent resumes with the answer and can ask again. |

For example, a planner trying to choose a migration strategy can ask its
researcher, “Which files still write the old format?” The researcher can use
its usual tools, then hand back the filenames and supporting evidence. The
planner receives the answer before deciding what to pass to the implementer.
The researcher's original node result stays available to Elisp code.

The sequence determines the recipient. Elisp steps and nested sequences
between two agents still execute in order. A parallel group, branch,
repeat, or other non-sequence container bounds the route. A node using
response completion also ends the route. Use `:save-as` and
`gptel-runner-get` to carry outputs across these
boundaries, for example when collecting parallel reviews. Follow-up turns
use the run's call and request budgets.

```elisp
(gptel-runner-defworkflow research-and-plan (:max-calls 8 :max-requests 20)
  (gptel-runner-sequence
   :id 'pipeline
   (gptel-runner-agent-step
    :id 'research :agent 'researcher
    :prompt "Inspect the storage format. Hand the evidence to the planner.")
   (gptel-runner-agent-step
    :id 'plan :agent 'planner :save-as 'plan
    :prompt "Plan the migration. Ask the researcher about any gaps first.")))
```

Ordinary assistant prose remains in the chat. If the model ends its turn
with prose, the call waits for feedback. From its dashboard row, use `? f`
to send another turn or `? a` to accept the current answer. Set
`:pause-after t` when even an explicit handoff needs human approval.
The runner applies the node's parser and validator to the accepted message
and stores the parsed result under `:save-as`. Prompt and context functions,
parsers, and validators all count toward the active duration budget. If one
reaches the deadline, the runner expires the current phase before sending a
request, accepting a result, or starting a repair. An agent with a JSON schema
receives the schema as instructions for the handoff message.

For a preset or provider that should complete a node on a normal text
response, set `:completion 'response` on its `gptel-runner-agent-step`.
That mode also supports the provider's usual structured-output mechanism.
To use response completion throughout a named workflow, write
`(:completion response)` in the options of `gptel-runner-defworkflow`.
For a single run, pass `:completion 'response` to `gptel-runner-start`.

### One pipeline API for local and background runs

Pipeline functions always receive the same run and node objects, whether
started with `gptel-runner-start` or by a job worker. Use these public contracts
throughout a pipeline; job definitions handle launching and scheduling.

| Need | Public API |
| --- | --- |
| Supply and read named data | `:inputs`, `gptel-runner-get` |
| Save a step result or another value | `:save-as`, `gptel-runner-put` |
| Inspect named values | `gptel-runner-outputs` (alist, including inputs and history) |
| Open a local node’s chat | `gptel-runner-node-buffer` (run and node object or ID) |
| Inspect a node | `gptel-runner-node-state`, `-outcome`, `-result`, `-error` |
| Resolve a node's workspace | `gptel-runner-node-workspace` (node object or ID) |
| Retain an existing file | `gptel-runner-publish-artifact` |
| Retain generated text | `gptel-runner-write-artifact` |
| List, locate, or read retained files | `gptel-runner-artifacts`, `-artifact-file`, `-read-artifact` |
| Feed a retained file to an agent | `gptel-runner-context-artifact` |

`gptel-runner-get`, `gptel-runner-outputs`, the four node inspection helpers,
and the three artifact readers also accept an invocation record returned by
`gptel-runner-invocation-get`. They read saved inspection data without loading
an executable run. Refresh the invocation record to observe a running worker.
Older invocation histories without exported node outcomes report that they are
unavailable. `gptel-runner-invocation-outputs` remains supported.

### Managed file outputs

Publishing owns storage for the copy and returns the same descriptor in both
environments. For generated text, no caller-managed temporary file is needed:

```elisp
(gptel-runner-elisp-step
 :id 'report :save-as 'report
 :function
 (lambda (run _node)
   (gptel-runner-write-artifact
    run "report.md"
    (format "# Report\n\n%s\n" (gptel-runner-get run 'analysis))
    "text/markdown")))

;; Or retain a copy of an existing file. Relative filenames use the run
;; workspace; for node overrides, expand from gptel-runner-node-workspace.
(gptel-runner-publish-artifact run "test-results" "results.json" "application/json")

;; These readers also work with a saved background invocation record.
(gptel-runner-artifacts run)
(gptel-runner-artifact-file run (gptel-runner-get run 'report))
(gptel-runner-read-artifact run (gptel-runner-get run 'report))

;; A later agent can consume the artifact saved under 'report.
(gptel-runner-agent-step
 :id 'review-report :agent 'reviewer :prompt "Review the report."
 :context (gptel-runner-context-artifact 'report))
```

Descriptors contain `:name`, `:file`, `:media-type`, `:epoch`, `:call-id` and
`:published-at`. `:file` is relative to managed output storage; always resolve
it through `gptel-runner-artifact-file`. `:epoch` is nil for local runs and the
worker generation for background runs. Publication appends to the artifact
registry; `:save-as` or `gptel-runner-put` separately names a descriptor on the
blackboard. Repeated publication under the same display name retains distinct
files, so retries and continuations do not overwrite earlier reports.

Runner records the producing call for publications made inside a synchronous
Elisp step or its owning chat. In an asynchronous Elisp step, capture
`gptel-runner-current-elisp-call` when the step starts and pass it as the
fifth argument to `gptel-runner-write-artifact` or
`gptel-runner-publish-artifact` in the callback. Publish before resolving or
rejecting the step. An attempt that has finished or been cancelled can no
longer publish and signals `user-error`. A manual publication made outside a
call normally has no producer.

Local files live in a unique private directory under
`gptel-runner-output-directory`; jobs retain them inside invocation history.
Files have mode 0600 and artifact directories 0700. Publication becomes visible
after the complete file is moved into place. The file-copy API leaves its
source untouched; the text API writes UTF-8. Managed output storage does not
require `:allow-writes`, which governs declared workspace writes.

Snapshots retain the output directory and artifact registry. Files survive
completion, forgetting a run, and snapshot deletion. Remove retained directories
explicitly when no longer needed; copying a snapshot alone does not copy its
files. These files can contain the same sensitive data as other run outputs.

See [artifact-pipeline.el](../examples/artifact-pipeline.el) for one pipeline that
runs unchanged locally or as a background job, without a provider.

### Finding nodes and inspecting outcomes

Inspect a run without searching its call history or requiring `:save-as`:

```elisp
(gptel-runner-find-node run 'review)       ; node object, or nil
(gptel-runner-list-nodes run)              ; root, then descendants
(gptel-runner-node-path run 'review)       ; root-to-review node objects
(gptel-runner-node-state run 'review)      ; pending, running, succeeded, ...
(gptel-runner-node-outcome run 'review)    ; state and available value
(gptel-runner-node-result run 'review 'unavailable)
(gptel-runner-node-error run 'review 'no-error)

;; A report for every node, including containers and unused branches.
(gptel-runner-map-nodes
 (lambda (node) (gptel-runner-node-outcome run node))
 run)

;; Select just the failed nodes, in workflow definition order.
(gptel-runner-list-nodes
 run (lambda (node) (eq (gptel-runner-node-state run node) 'failed)))
```

Traversal helpers accept a run, workflow object, registered workflow name,
or node used as a subtree root.  They visit each node before its children,
in definition order, including unused branch arms and try handlers.  Repeat
bodies appear once.  An optional predicate on `gptel-runner-list-nodes`
filters nodes without pruning their descendants.

State, outcome, result, and error helpers take a run object and either a node
object or its ID.  Unknown IDs signal an error; `find-node` and `node-path`
return nil when absent.  Nodes and outcome values are shared with the run;
treat them as read-only.

Outcomes use the same shape for agent, Elisp, and container nodes:

```elisp
(:node check :state pending)                  ; not reached yet
(:node check :state running)                  ; no accepted result yet
(:node check :state succeeded :value nil)      ; successfully returned nil
(:node check :state failed :value (:type ...)) ; failed with these details
(:node check :state skipped :value branch-not-selected)
```

The `:value` key is present for every known terminal outcome, even when its
value is nil.  `gptel-runner-node-result` returns only successful values and
uses its optional default for failures or unavailable results.  Thus a
non-nil default distinguishes successful nil from missing output.
`gptel-runner-node-error` returns data for failed, blocked, stalled, or
cancelled nodes, with its optional default for other states or missing data.
Node state describes workflow progress; individual call states such as
`retry-wait` and `waiting-feedback` remain available on calls.

Agent outcomes contain parsed, validated outputs; existing empty-response
and parser validation rules still apply.  Elisp nodes accept nil.  Sequence
success yields nil; branches propagate the selected child's value; repeats
propagate the finishing body's value (or nil if already satisfied); parallel
success yields its collected child outcomes; try nodes preserve the body or
handler outcome unless cleanup fails.

Outcomes survive checkpoint recovery even when historical calls are absent.
They describe the current execution: repeat iterations, retries, and new
continuation cycles clear outcomes only for nodes being reset.  Use repeat
history options when you need earlier iterations.  Older v2 snapshots still
load, but completed nodes without stored outcomes omit `:value`; they are
not reported as successful nil.  Check `plist-member` when reading that
distinction directly.

### Mixing Elisp and agent steps

Use `gptel-runner-elisp-step` for local operations such as reading files,
transforming agent output, checking results, or publishing artifacts.  Its
`:function` receives `(run node)` and returns the node's output.  `:save-as`
makes that value available to later steps through `gptel-runner-get`:

```elisp
(gptel-runner-defworkflow mixed-pipeline (:max-calls 1)
  (gptel-runner-sequence
   :id 'pipeline
   (gptel-runner-elisp-step
    :id 'prepare :save-as 'source
    :function (lambda (_run _node)
                (with-temp-buffer
                  (insert-file-contents "README.md")
                  (buffer-string))))
   (gptel-runner-agent-step
    :id 'summarize :agent 'summarizer ; Register this agent first.
    :prompt (lambda (run _node)
              (concat "Summarize this project:\n"
                      (gptel-runner-get run 'source)))
    :save-as 'summary)
   (gptel-runner-elisp-step
    :id 'format :save-as 'report
    :function (lambda (run _node)
                (list :summary (gptel-runner-get run 'summary)
                      :characters (length (gptel-runner-get run 'summary)))))))

(setq my-run (gptel-runner-start 'mixed-pipeline :workspace "/path/to/project/"))
;; Once the run succeeds:
(gptel-runner-get my-run 'report)
```

The [mixed Elisp example](../examples/mixed-elisp.el) includes a fake-driver
invocation you can try without a model connection.  Entirely local workflows
can load just `gptel-runner-flow` and need no driver or registered agents.

Elisp steps work inside sequences, branches, parallel groups, and repeat
bodies, including repeat history collection.  Any return value is valid,
including `nil`, empty strings, lists, and hash tables.  Outputs and errors
appear in the event journal and background history; the dashboard labels
these calls `Elisp`.  Opening a local Elisp row shows the event journal.

Each function runs in a temporary buffer with `default-directory` set to its
effective `:workspace`.  Set `:workspace-mode 'write` for functions that modify
the workspace and start the run with `:allow-writes t`.  The default mode is
`read`; these declarations are scheduling metadata, not access restrictions.
Elisp steps share concurrency limits and writer locks with agent calls,
including background worker locks, and consume neither `:max-calls` nor
`:max-requests`.  They execute trusted Lisp directly, without gptel tool
confirmation.

By default, functions run synchronously in the owning Emacs process, even
inside a parallel group.  Keep them short; long computations block that
process, and timers cannot preempt Lisp that does not yield.  The runner
checks elapsed duration again before accepting a function's return value.
Elisp steps have no agent conversation; use `gptel-runner-pause-run` to pause
their workflow.

An error fails the node with `:type 'elisp-error`; quitting cancels it.
`:retries` defaults to zero and opts into additional attempts after errors.
Agent-only options such as `:prompt`, `:parser`, `:validator`, `:context`, and
`:pause-after` are rejected on Elisp steps; inherited context still applies
to agent steps.  Put transformations and validation in the function itself.

Checkpoint recovery retains completed Elisp nodes and their outcomes.
Unfinished nodes restart, and `gptel-runner-retry :from-node` accepts Elisp
step IDs.  Use stable explicit IDs and reload the workflow's function
definitions before restoring a snapshot.  Outcome values must be readable Lisp
data.  Functions with side effects should tolerate repeated execution after
retries or recovery; pausing or cancellation cannot undo effects already made.

### Asynchronous Elisp steps

Set `:async t` to start asynchronous work.  The function receives
`(run node resolve reject)` and returns promptly.  Call `(funcall resolve value)`
to succeed, including with `nil`, or `(funcall reject error-data)` to fail with
`(:type elisp-error :error ERROR-DATA)`.  The first callback wins; duplicates
and callbacks from cancelled, paused, timed-out, or superseded attempts are
ignored.  Inline callbacks are supported, with completion deferred until
startup returns.  Errors or quits before completion fail or cancel the step.

The return value must be `nil` or a cleanup function accepting one reason:
`succeeded`, `failed`, `cancelled`, `paused`, or `timeout`.  Once startup has
returned, cleanup runs once before releasing concurrency and writer locks or
starting a retry.  Use it to stop processes, cancel timers, and release buffers.
Cleanup may trigger process sentinels safely; their old callbacks are already invalid.
Cleanup errors and quits produce an `elisp-cleanup-error` event and do not
replace the step's outcome.  Startup must release any resources it acquired
if it signals before returning its cleanup function.

```elisp
;; This snippet needs lexical-binding, as do closures used by process sentinels.
(gptel-runner-elisp-step
 :id 'wait :async t :timeout 5 :save-as 'result
 :function
 (lambda (_run _node resolve _reject)
   (let ((timer (run-at-time 0.1 nil (lambda () (funcall resolve 'ready)))))
     (lambda (_reason) (cancel-timer timer)))))
```

Optional `:timeout` is a positive finite number of seconds from admission,
excluding time spent queued.  Expiry fails the attempt with
`(:type elisp-timeout :timeout SECONDS)` and runs cleanup with `timeout`.
`:retries` also applies to rejections and timeouts; every new attempt gets a
fresh timeout.  `:timeout` works for synchronous Elisp steps too, subject to
Emacs yielding.  A run's `:max-duration` still bounds the whole workflow.

Startup and cleanup run in temporary buffers in the step's workspace.
Asynchronous handlers should capture their own buffers and other resources;
the startup buffer is gone when the function returns.  An unfinished async
step keeps its concurrency slot and writer lock until completion or cleanup.
Pausing cleans up the attempt; resume or snapshot recovery restarts it with
fresh callbacks and timeout.  Runtime callbacks, timers, and cleanup functions
are never serialized.  If pause or cancellation occurs while startup yields,
the returned cleanup runs as soon as startup returns.

The [async Elisp example](../examples/async-elisp.el) runs `git status` in a
subprocess, resolves or rejects from its sentinel, and cleans up on every exit.

### Failure recovery and cleanup

Use `gptel-runner-try` to recover from a failed operation and continue the
workflow.  Its `:body`, `:catch`, and `:finally` are ordinary workflow nodes,
including sequences, parallel groups, agent calls, and Elisp steps:

```elisp
(gptel-runner-try
 :id 'fetch-report
 :error-as 'report-failure
 :save-as 'report
 :body (gptel-runner-agent-step
        :id 'fetch :agent 'researcher :prompt "Prepare the report.")
 :catch (gptel-runner-elisp-step
         :id 'fallback
         :function (lambda (run _node)
                     (let ((failure (gptel-runner-get run 'report-failure)))
                       (list :status 'unavailable
                             :reason (plist-get failure :value)))))
 :finally (gptel-runner-elisp-step
           :id 'finish-report
           :function (lambda (run _node)
                       (gptel-runner-put run 'report-attempt-finished t))))
```

The body is required, along with at least one of `:catch` and `:finally`.
By default, the handler catches `failed` outcomes after the body's configured
retries and output repairs have finished.  Use
`:catch-states '(failed blocked stalled)` to also recover from blocked or
stalled work, or a subset to handle only those outcomes.  Errors in branch
and repeat predicates become `failed` outcomes with `:type 'flow-error`.

`:error-as` receives `(:node BODY-ID :state STATE :value VALUE)` before the
handler or cleanup starts, or nil on body success.  The value is the original
failure data; the ID identifies the body subtree.  The error key is cleared
when a new body attempt starts.  It must differ from `:save-as`.

A successful handler makes the try succeed and allows the enclosing sequence
to continue.  `:save-as` receives the successful body or handler value,
including nil.  Without a matching handler, the body's failure propagates.
Cleanup runs after the body and any handler, even if the handler fails.
Successful cleanup preserves their outcome; failed cleanup becomes the try's
failure.  A handler or cleanup failure can be caught by an enclosing try.
The original child failures remain visible in node states and the event log.

Recovery and cleanup obey ordinary concurrency, workspace permissions, and
budgets.  An Elisp handler can still finish local work after an agent call or
request budget is exhausted.  Cancellation (including a cancelled parallel
sibling) and run duration expiry stop immediately without starting recovery
or cleanup; `:finally` is workflow cleanup, not an Emacs `unwind-protect`.

Pausing or restoring a snapshot resumes the current phase without rerunning
an already failed body while handling it.  Retrying a failed try resumes its
failed phase; `gptel-runner-retry :from-node` can explicitly revisit an earlier
step.  A new repeat iteration or `gptel-runner-continue` starts a fresh try.
Use stable node IDs and serializable outputs for durable checkpoints.

### Bounded run finalization

Wrap the entire workflow in `gptel-runner-finalize` to publish results
after success, failure, or a blocked or stalled outcome. The wrapper must
be the workflow root. Its `:body` and `:finally` are ordinary workflow nodes.

When the body exhausts a request, call, duration, or repeat limit, Runner
immediately marks the run failed, skips the finalizer without spending its
allowance, and preserves the checkpoint. This default
(`:on-budget-exhausted 'defer`) also applies to a provider failure that
consumes the last available call or request.

Use `? b` in the local dashboard to increase the limit and resume. The
finalizer runs after the resumed body finishes unless it exhausts a limit
again. A successful last attempt still counts as success.

To publish a partial report on every budget failure, set
`:on-budget-exhausted 'finalize` on the root wrapper. This opts into the
previous behavior. The finalizer uses its own allowance and the run keeps
the original failure.

```elisp
(gptel-runner-start
 (gptel-runner-finalize
  :id 'publish-run
  :body my-workflow-node
  :max-duration 30               ; separate finalizer allowance, required
  :max-calls 0                   ; this finalizer only uses local Elisp
  :max-requests 0
  :on-budget-exhausted 'finalize  ; publish partial results on exhaustion
  :on-cancel 'finalize            ; opt in; default is 'skip
  :finally
  (gptel-runner-elisp-step
   :id 'publish-partial-results :save-as 'report
   :function
   (lambda (run _node)
     (gptel-runner-write-artifact
      run "partial-results.el"
      (prin1-to-string
       (list :outcome (plist-get (gptel-runner-finalization-outcome run) :body)
             :results (gptel-runner-get run 'review-history)))))))
 :max-duration 600)
```

The finalizer shares the run's blackboard, node outcomes, workspace rules,
concurrency limits, and driver. It receives a fresh, separate budget:
`:max-duration` must be positive and finite; `:max-calls` and `:max-requests`
are nonnegative integers, each defaulting to 1. These allowances include
retries and repairs. Body work is stopped before finalization starts, and
late body results are ignored. The finalizer's allowance cannot be increased
with `gptel-runner-extend`; pause stops its active-duration clock and resume
uses what remains. Emacs timers cannot interrupt synchronous Lisp that does
not yield. The runner checks the finalizer’s own clock when its prompt and
context functions, parsers, validators, flow predicates, and Elisp steps return.

Cancellation remains an immediate stop by default. `:on-cancel 'finalize`
explicitly permits finalization after a run or body cancellation. Cancelling
again while the finalizer runs always stops it. `try :finally` keeps its
existing cancellation and duration behavior.

The run stays `running` during finalization and calls its terminal callback
only afterward. The run's final state and terminal data preserve the **body's
outcome**, even if the finalizer fails, expires, or is cancelled. Inspect
`gptel-runner-finalization-outcome`: `:body` and `:result` are separate
`(:state STATE :value VALUE)` records, and `:phase` is `finalizing` or
`complete`. A skipped finalizer has `:result (:state skipped :value
run-cancelled)` or `:result (:state skipped :value budget-exhausted)`.
The record is nil until the body finishes. Budget records
are `gptel-runner-budget` objects: `:body-budget` retains body accounting,
while `:budget` records finalizer accounting after it runs. The ordinary run
budget refers to the active phase and is restored to the body budget when
finalization completes. A failed publication therefore remains observable
without replacing the original failure or exhaustion reason.

Snapshots retain both outcomes, the current phase, and its remaining budget.
Resuming a paused finalizer continues its safe checkpoint without rerunning
the body. Retrying, extending, or continuing a terminal run prepares a fresh
finalizer for the next body outcome; `retry :from-node` targets must belong
to the body. Finalizers should publish idempotently, since an unfinished step
can restart after pause or process interruption. Finalizers use the same
artifact APIs for local runs and background invocation history.

### Per-node workspaces

Set `:workspace` on an agent or Elisp step to run it in a different directory.
An omitted or nil value inherits the workspace passed to `gptel-runner-start`.
Relative paths are resolved from that run workspace; absolute paths are used
directly.  Overrides must name existing directories and are validated before
any calls start.

For example, with a registered `researcher` agent, three nodes can research
three repositories concurrently:

```elisp
(defun example/research-prompt (run node)
  (format "Research this goal: %s\nWorkspace: %s\nReturn your findings."
          (gptel-runner-run-goal run)
          (gptel-runner-node-workspace run node)))

(gptel-runner-defworkflow multi-workspace-research (:max-concurrency 3)
  (gptel-runner-parallel
   (gptel-runner-agent-step
    :id 'research-a :agent 'researcher :workspace "/projects/repo-a"
    :prompt #'example/research-prompt :save-as 'findings-a)
   (gptel-runner-agent-step
    :id 'research-b :agent 'researcher :workspace "/projects/repo-b"
    :prompt #'example/research-prompt :save-as 'findings-b)
   (gptel-runner-agent-step
    :id 'research-c :agent 'researcher
    :prompt #'example/research-prompt :save-as 'findings-c)))

(gptel-runner-start 'multi-workspace-research
 :goal "Compare the authentication implementations"
 :workspace "/projects/repo-c")
```

Use `gptel-runner-node-workspace` in prompt and context functions to get the
selected node directory.  `gptel-runner-run-workspace` continues to return the
run's default.  Each worker buffer uses its node directory as
`default-directory`.  Workspace overrides belong to agent and Elisp steps;
sequence, parallel, branch, and repeat nodes do not set a subtree workspace.

Within a run, writers targeting the same canonical directory (including
symlink aliases) are serialized.  Writers in different directories can run
concurrently up to `:max-concurrency`.

### Starting context and artifacts

Add `:context` at any workflow level to prepend stable project knowledge to
the next workflow prompt for each affected agent node.  A context value is one
source or a list of sources.  Each source can be an inline string, a function
of `(run node)` that returns a string (or nil to omit itself), or a file
descriptor produced by `gptel-runner-context-file` or
`gptel-runner-context-artifact`.  `node` is the target
agent step even when the function belongs to a broader scope:

```elisp
(defun example/current-plan-context (run _node)
  (when-let ((plan (gptel-runner-get run 'plan)))
    (format "The accepted plan is:\n%s" plan)))

(gptel-runner-register-agent
 'implementer :preset 'runner-implementer :workspace-mode 'write
 :context (list "Follow the repository conventions exactly."
                (gptel-runner-context-file "docs/architecture.md")))

(gptel-runner-defworkflow context-aware
    ;; Workflow options are quoted by the macro, so write file descriptors
    ;; as data here.  This context reaches every agent in the workflow.
    (:context ((:file "docs/release-plan.md")))
  (gptel-runner-sequence
   :id 'delivery
   :context "Keep all changes within the requested feature."
   (gptel-runner-agent-step
    :id 'plan :agent 'planner :prompt #'example/plan-prompt
    :save-as 'plan)
   (gptel-runner-repeat-until
    :id 'implementation-cycle :max 3
    :context #'example/current-plan-context
    :until #'example/review-passed-p
    :body
    (gptel-runner-agent-step
     :id 'implement :agent 'implementer
     :context "Run the focused tests before returning."
     :prompt #'example/implementation-prompt))))
```

Context is additive and appears from broadest to narrowest: workflow, optional
`gptel-runner-start :context`, registered agent, then each node from the root
through the agent step.  The step's ordinary `:prompt` follows all starting
context.  Context on a sequence, repeat, parallel, or branch is inherited only
by agent steps in that subtree.

When a node repeats in the same live chat, the gptel driver sends an unchanged
starting context once across consecutive workflow turns. It keeps the first
copy still in the outgoing history, even when gptel limits earlier messages.
Each task, handoff and feedback message stays intact. A changed context, a
reopened chat or an uncertain match keeps the full context on the new turn.
For format repairs, the driver omits the copy of the invalid output only
when the preceding response or handoff still contains that exact output.
It checks again on later turns as messages fall out of history.
The chat transcript and saved call prompts always include the original text.

Relative file names at every context scope are resolved from the receiving
agent node's effective workspace.  Use absolute paths for files shared across
different workspaces.  Files and context
functions are evaluated when each call is prepared, so a later sequence step
or loop iteration sees updated artifact contents.  Missing or unreadable files
and non-string function results are reported as context errors.  Use
`gptel-runner-start :context` for context specific to one run:

```elisp
(gptel-runner-start 'context-aware
 :goal "Implement the requested change"
 :workspace (project-root (project-current t))
 :context "The migration must remain backward compatible."
 :allow-writes t)
```

With gptel-agent's managed project instructions loaded, each `:file` path
also selects the instructions for its directory. For example, including
`frontend/notes.md` places the notes in the user turn and lets gptel-agent
supply `frontend/AGENTS.md` in the system prompt from the first request.
Existing `(:file "AGENTS.md")` declarations select that scope too. The agent
refreshes the rules on each send and honors the chat's project-instructions
setting. Editable chat copies opened from the background dashboard retain
the declared paths, so a follow-up reads the current rules from disk.
Without managed instruction support, an explicit `AGENTS.md` file
uses the runner's ordinary starting-context behavior.

Every workflow has decision memory enabled by default.  Record a workflow-wide,
run-scoped choice from Lisp with:

```elisp
(gptel-runner-record-decision
 run
 "Use SQLite instead of JSON for concurrent state updates"
 "The implementation requires atomic writes")
```

`gptel-runner-record-decision` appends an entry with its time and, when called
from a runner worker, its source call and node.  Its first argument may also be
the displayed run ID, such as `"run-17"`.  `gptel-runner-decisions` returns the
ordered log.  Before each later agent call, the runner adds the current
decisions to its prompt as workflow constraints.  Set
`:decision-memory nil` in the workflow options or `gptel-runner-start` call to
disable this automatic prompt propagation.

Use `M-x gptel-runner-add-decision` to record a decision manually.  In a
worker buffer it uses the current call as provenance; in the dashboard it uses
the run or call row at point; elsewhere it prompts for a session-local run.
It is also available as `d` inside the dashboard action menu.

Add `:pause-after t` to an agent step when its successful response must be
reviewed before the node completes and the next pipeline node starts:

```elisp
(gptel-runner-agent-step
 :id 'plan
 :agent 'planner
 :prompt #'plan-prompt
 :save-as 'implementation-plan
 :pause-after t)
```

The dashboard refreshes every two seconds while visible and skips polling
while buried. Unchanged invocation manifests are reused between refreshes. Set the
interval in seconds, or use `nil` to disable automatic refresh:

```elisp
(setq gptel-runner-dashboard-refresh-interval 5.0)
```

Changes take effect on the next refresh; press `g` to apply one immediately.
The dashboard keeps its permanent keymap small:

| Key | Dashboard action |
| --- | --- |
| `RET` / click | Review pending tools, read a final result, or open the selected node or run |
| `TAB` | Expand or collapse a run's nodes |
| `?` | Open the dashboard action menu |
| `g` | Refresh the dashboard |
| `q` | Quit the dashboard |

The action menu groups inspection, call, run, persistence, and management
commands in a transient popup.  Each action has a visible mnemonic suffix, and
actions that do not apply to the selected row or its current state are greyed
out.  For example, `a` accepts a call only while it awaits human feedback,
whereas `r` resumes an entire paused run.  Snapshot loading, column changes,
and cleanup remain available in the menu without occupying permanent keys;
all actions can also be invoked by command name through `M-x`.
Workflow headers contain their run summary rows, and each run contains its
agent and Elisp call rows; registered workflows with no runs remain visible.  The
automatic refresh timer is stopped when the dashboard buffer is closed or
changes to another major mode.

While a tool call is in progress, its agent-call row enters the
`waiting-tool` state and displays `Calling TOOL-NAME...`.  This makes tools
that wait for user input, such as `AskUserQuestion`, visible without opening
the agent transcript. For a background node with questions pending, press
`RET` on the row and choose **Answer questions** in the node panel.
When a node or one of its child discussions or subagents needs permission,
both the node and run rows show pending approval counts. Press `RET` on
the run to open the first waiting node, even when the tree is folded.
On the node, press `RET`, click the row, or use `? y` to review
the tool names, arguments, and requesting conversations together. Choose
**Approve once** for one request or press `a` to approve all requests shown for
that node. Use `? v` on the dashboard row to open the chat directly.

With an updated `gptel-agent`, an outside file request can also offer
**Approve + remember folder**. Check the displayed directory before choosing
it. The requesting conversation can then use files in that directory and its
subdirectories without another outside-path prompt. Other nodes and child
conversations keep their own permissions. Ordinary tool confirmations and
file reviews still apply. Use **Revoke outside access** in the review to
clear grants. They also expire on pause, completion, restart, or a working
directory change.

**Approve tools for the rest of a run.** On a running workflow or node,
press `? u` in the dashboard or `u` in the tool review or background panel.
Confirm once to approve every pending and future tool request in the run,
including parallel nodes, subagents and child discussions. The run row
shows `auto-approve`. Use the same key again to restore the usual confirmation
settings for future requests.

Use this only for trusted workflows. Tools can run shell commands and
change files outside the workspace without prompting. With the updated
`gptel-agent`, new edits skip file review. Existing review queues stay open
and keep their staging behavior. Tool policies, questions and explicit
workflow pauses such as `:pause-after t` still apply.

To start with automatic approval, pass `:auto-approve-tools t` directly.
Workflows with write steps still require `:allow-writes t`.

```elisp
(gptel-runner-start 'implement-review
                    :goal "Update the parser and run the tests"
                    :allow-writes t :auto-approve-tools t)
```

In Lisp, use `(gptel-runner-set-auto-approve-tools run t)` to turn it on
or pass `nil` to turn it off. The setting follows the same run through
pauses and checkpoints and expires when the run finishes. Other runs and
ordinary chats keep their own settings. To opt in on every fresh launch,
set the option in `gptel-runner-defworkflow` or a job's `:arguments`.
Pass `:auto-approve-tools nil` at launch to override a workflow default.

On a successful run or its last call, the result view shows plain text in
chunks of 65,536 characters. Use **Show more** to read further. The local
event journal (`? e`) opens on the latest 200 events and limits each preview.
Use **Show earlier events** to read back through the run.

Dashboard columns are a configurable set.  Their order in the value is
ignored so the table keeps a stable canonical layout:

```elisp
(setq gptel-runner-dashboard-columns
      '(item agent state project goal elapsed))
```

Available symbols are `item`, `workflow`, `run`, `node`, `call`, `job`, `agent`, `state`,
`project`, `goal`, `elapsed`,
`attempts`, `iteration`, `requests`, and `calls`.  Press `g` in an open
dashboard after changing the variable, or choose `V` from the `?` action menu
to toggle one column interactively.  The same action is available as
`M-x gptel-runner-dashboard-toggle-column`.
The project is the final component of the run's workspace. For older
worker records Runner falls back to the saved job workspace or base directory.
The `iteration` column shows the one-based iteration of the innermost repeat
when the call was queued. Calls outside repeats and older saved calls without
an iteration show `-`.
The default `item` column groups job/workflow runs and their nodes into a compact
tree.  Press `TAB` on a run or node to collapse or expand that run; press `RET`
or click a row to open it.  Separate workflow, run, node, and job columns remain
available for a wider table.  Rows stay on one line instead of
wrapping, and the current row is highlighted.  Values longer than their column
are shortened with an ellipsis so later columns stay aligned; hovering the
shortened value shows its complete text.  The spelling
`gptel-runner-dashboards-column` is accepted as an alias, although
`gptel-runner-dashboard-columns` is the preferred option name.

The action menu uses `x` to forget the selected run, `X` to unregister the
selected workflow and forget its retained runs, and `C` to clear all terminal
runs.  These commands are also available through `M-x` with the
`gptel-runner-dashboard-` prefix.  With a prefix argument, they delete the
corresponding snapshots as well.  Cleanup kills retained worker and event
buffers but preserves durable snapshots by default.  Active runs are
protected: pause or abort them before cleanup.  Paused runs may be forgotten
because their snapshot remains recoverable unless snapshot deletion was
explicitly chosen.  Programmatically use `gptel-runner-abort-call` and
`gptel-runner-abort-run`; cleanup is available through
`gptel-runner-forget-run`, `gptel-runner-forget-workflow`, and
`gptel-runner-unregister-workflow`.  Every appended `gptel-runner-event` is
also passed to `gptel-runner-event-hook`.

Each agent node owns a gptel buffer named `*gptel:WORKFLOW/NODE*`. The buffer
contains the prompt, assistant replies, and the tool and reasoning blocks
enabled by your gptel settings. You can edit or continue the conversation
with the usual gptel commands. While the run is unfinished, its node chats
stay alive. Close the window or bury the buffer to hide a chat. Use the
dashboard's `? p` to pause a node for feedback or `? k` to abort it.
An accepted workflow result changes when the
runner completes a new turn or you explicitly accept a revision. Set
`gptel-runner-retain-worker-buffers` to nil to close the buffers when the run
finishes. Elisp and control-flow nodes have inspectable outcomes.

### Human feedback in an agent buffer

To redirect a running gptel node, select its row and press `? S`. You can
also run `M-x gptel-runner-dashboard-steer` in a local node chat or call
`(gptel-runner-steer call "Focus on the failing import first.")` from Lisp.
The node finishes its current response or tool batch, then receives your
messages in order on its next model request. A pending approval still needs
a decision. If the agent was about to finish, the pending instructions
give it another turn before the workflow accepts the result. Normal request
and duration limits apply. Pausing or cancelling the request discards any
undelivered steering messages.

To change an instruction before delivery, press `? E` on the local node
row or use `M-x gptel-runner-dashboard-edit-steering` in its chat. Select
the instruction if several are queued. Edit the text and press `RET`, or
clear it and confirm removal. `C-g` leaves the queue unchanged. Edits keep
the original position. If the instruction was sent or changed while you
were typing, reopen the queue. Tool approvals and internal prompts stay
separate. The event journal retains the original submission.

From Lisp, `(gptel-runner-steering-pending call)` returns `(ID . TEXT)`
pairs in delivery order. Use `(gptel-runner-steering-edit call id text)`
to replace an instruction, or pass `nil` for the text to remove it. Each
successful edit retires that ID.

Use `M-x gptel-runner-pause-call` in an active worker buffer, or select its
dashboard row and choose `p` from the `?` action menu.  The provider request is
stopped and the node waits for your input in its chat.  Add your correction, use the normal gptel commands to
obtain a new response, then run
`M-x gptel-runner-complete-call-from-buffer`.  An active region is used when
present; otherwise the latest gptel response is returned to the workflow.  The
workflow then continues from that node's original continuation.

You can also send the correction with `? f` on the waiting node. Feedback
starts a new user turn after the rendered replies and tool output. Any unsent
draft stays below that turn and is excluded from the request.

This is deliberately different from `gptel-runner-abort-call`: aborting is a
terminal cancellation, while pausing enters the `waiting-feedback` state.

For a planned approval point, put `:pause-after t` on the agent step. The
call holds the proposed handoff in `waiting-feedback` until you accept it.
Choose `f` from the dashboard action menu to request a revision, or use `v`
to visit the chat. Choose `a` to accept, or run
`M-x gptel-runner-complete-call-from-buffer`. With a region selected in the
chat, the selected text becomes the result. Otherwise the runner accepts
the latest revision, or the proposed handoff if you have kept it as submitted.
The background panel shows that default in **Result**. If a revision fails
or is interrupted, the last complete proposal remains available. Partial
output stays in the chat for inspection.
Acceptance runs the parser and validator and releases the workflow continuation.

For a named workflow, save the session while the gate is waiting. After
reopening it, visit the node, revise the answer if needed, then run
`gptel-runner-complete-call-from-buffer`. The runner validates the answer
and continues from that node. If parallel reviewers are waiting for feedback,
accept each saved answer before the workflow advances. Explicitly resuming
the entire run starts fresh turns for unfinished nodes.

### Collecting loop history for a final summary

Agent `:save-as` values normally describe the latest iteration because each
iteration writes the same blackboard keys.  A repeat node can retain ordered
snapshots of selected keys with `:collect-keys` and `:save-history-as`:

```elisp
(gptel-runner-sequence
 :id 'review-and-summarize

 (gptel-runner-repeat-until
  :id 'review-cycle
  :max 5
  :until #'review-passed-p
  :collect-keys '(implementation-report review-result)
  :save-history-as 'review-history
  :body
  (gptel-runner-sequence
   (gptel-runner-agent-step
    :id 'implement
    :agent 'implementer
    :prompt #'implementation-prompt
    :save-as 'implementation-report)
   (gptel-runner-agent-step
    :id 'review
    :agent 'reviewer
    :prompt #'review-prompt
    :save-as 'review-result)))

 (gptel-runner-agent-step
  :id 'summarize
  :agent 'summarizer
  :prompt
  (lambda (run _node)
    (format
     (concat "Create the final report from this ordered revision history. "
             "Write the requested document and return its path.\n\n%S")
     (gptel-runner-get run 'review-history)))
  :save-as 'final-report))
```

Both repeat options are required together.  Every collected key must be a
declared blackboard destination written somewhere in the repeat body, while
the history destination must not be written by the body.  After every
successful body iteration, before `:until` or `:stop-when` is evaluated, the
runner appends an entry to `review-history`:

```elisp
((:iteration 1
  :values ((implementation-report . "first attempt")
           (review-result . "needs revision")))
 (:iteration 2
  :values ((implementation-report . "revised attempt")
           (review-result . "approved"))))
```

Entries and collected keys retain declaration order, including the final
successful iteration.  Each entry includes the keys that workflow nodes wrote
during that iteration, including writes inside nested repeats.  A try with
`:error-as` records its body's error when a handler recovers, and records a
present nil when the body succeeds.  Skipped writers and reused results from
a previously collected iteration contribute no entry for their key.
Collected structured values are copied when captured so later
iterations cannot mutate earlier list or vector data.  Because the history is
an ordinary blackboard value, durable snapshots preserve it and downstream
prompt functions read it with `gptel-runner-get`.

Use nonnegative integers for `:max-requests` and `:max-calls`. Zero prevents
the first request or call. Use a positive, finite number of seconds for
`:max-duration`. A limit of `nil` leaves that budget unlimited.

You can raise finite limits while a run is running or paused. Add whole
requests and calls, and use positive, finite increments for active seconds.

```elisp
(gptel-runner-extend my-run
 :additional-calls 6
 :additional-requests 8
 :additional-duration 300)
```

The new limits take effect immediately without restarting workflow nodes or
in-flight calls.  Extending active duration replaces the existing deadline
timer while retaining the time already consumed.  Unlimited budgets remain
unlimited.  From the dashboard, select a run or call row and choose `b` from
the action menu to enter additions for its finite limits.

The same function recovers a run that already failed because `:max-requests`,
`:max-calls`, or `:max-duration` was exhausted.  It increases the exhausted
finite budget and continues from the safe checkpoint:

```elisp
(gptel-runner-extend "run-5"
 :additional-calls 6
 :additional-requests 8)
```

Recovery preserves completed nodes and blackboard values. If a provider
error consumed the last allowed call or request, use the same command to
retry that step. Increase every exhausted budget. The runner reports any
missing keyword before restarting.

### Retry unsuccessful work with the same goal

When a run failed for a reason other than an exhausted run or repeat budget,
retry its safe checkpoint without changing the goal:

```elisp
(gptel-runner-retry "run-17")
```

Previously succeeded nodes and their blackboard results remain complete,
except for completed blocked or stalled repeat bodies, which restart as a
whole.  The failed, blocked, stalled, or cancelled node is retried, and
following sequence nodes remain gated until it succeeds.  The function accepts either a run
object or the string ID displayed in the dashboard.  An optional `:callback`
applies to the retry's next terminal transition.  Select a dashboard run or
call row and choose `t` from its action menu for the same operation.

For an interrupted model request, let the automatic retries finish first.
The dashboard shows the cause, the next attempt and the delay. Hover over
a shortened status to see the full message. Runner keeps completed tool
results and retries only the interrupted provider request. A rate limit
can require a longer wait than the usual backoff.

If retries run out, inspect the chat and workspace for effects of earlier
tools before using `? t` to start a new call at the failed step. If the run
has exhausted a budget, use `? b` to extend its limits and resume. For a
token limit, shorten the requested output or raise the provider's output
limit before retrying. For filtering or refusal, review the provider's
message and adjust the task. Runner keeps incomplete text out of later
steps.

When a repeat body is interrupted, retry and resume finish the current
iteration before checking `:until` again. For example, if review approves
a change and publication fails, retry resumes at publication. A completed
parallel group keeps all its child outcomes, including failures collected
by the group, when you retry a later step.

For a reviewer that returned a valid `BLOCKED` verdict, the call itself may
show `succeeded`: the enclosing repeat's `:stop-when` predicate blocked the
run.  Plain retry restarts that completed repeat body, including its
implementer.  To fix the environment and rerun only the reviewer before
continuing the pipeline:

1. Fix the problem in the workspace, such as installing the missing test
   dependency or starting a required service.
2. Open `M-x gptel-runner-show-dashboard` and select the reviewer's call row.
3. Press `?`, then `T` (Retry from this node).  Optionally describe what you
   fixed; the reviewer receives that note in its new prompt.

The same operation is available from Lisp:

```elisp
(gptel-runner-retry "run-17"
 :from-node 'review
 :feedback "Installed the missing test dependency. Please rerun the tests.")
```

Use the workflow step's `:id` for `:from-node`.  This creates a fresh agent
call against the current workspace with the original goal.  Earlier completed
steps and independent successful parallel siblings are kept.  The selected
node and later sequence nodes recompute their results. When several steps
save to the same key, the retry restores the value displaced by the steps
being rerun, including a stored nil. A failed step that never wrote its
output leaves its predecessor's value available. Downstream steps wait until
their prerequisites succeed. Selecting a historical call retries its node
in the current workflow state.  Repeat histories remain available, and completing the
retried body consumes another iteration.  Existing call, request, duration,
and repeat limits still apply.

`:feedback` also works without `:from-node`, in which case it is included in
the next dispatched agent prompt.  After restarting Emacs, load a saved run
with `gptel-runner-load-run`, then use `gptel-runner-retry` with its run object
and node ID, or select the saved agent row in the dashboard.  Durable
recovery requires enabling `:persist t` before leaving the original session.
Snapshots made before displaced values were recorded can recover earlier
outputs from saved node outcomes or repeat history. If an overwritten value
is unavailable, such as an original input missing from an older snapshot,
targeted retry reports the key and leaves the run at its checkpoint. Start
a new run with the original inputs when the saved data cannot recreate them.

`gptel-runner-retry` deliberately rejects exhausted request, call, duration,
and repeat limits because retrying without more capacity would immediately
fail again.  Use `gptel-runner-extend` for run-level budgets or
`gptel-runner-extend-repeat` for a repeat limit.  If work started by one of
those extension commands fails after consuming its added capacity, an explicit
retry reuses the previous increment instead of asking for the same extension
again.  The reapplied increment is recorded on the `run-retried` event.

### Follow up after a finished pipeline

After inspecting the workspace produced by a finished run, continue the same
pipeline with a human observation as its new goal:

```elisp
(gptel-runner-continue
 my-run
 "The command works, but its error output needs to name the invalid option."
 :context '("Keep exit code 2." "See the existing --help output for wording.")
 :additional-calls 4
 :additional-requests 4)
```

For a succeeded run, the complete workflow runs again against the same
workspace.  Values owned by workflow nodes are archived and then cleared
before that new cycle, preventing an old branch or review verdict from
satisfying it accidentally.  For a failed, blocked, stalled, or cancelled run,
continuation instead resumes at the safe checkpoint: completed nodes stay
complete, the failed or unfinished node is retried, and following nodes run
only after it succeeds.

In either mode, the observation becomes `gptel-runner-run-goal` and is
automatically included, together with the preceding goal, in every new agent
prompt.  Calls, events, decisions, and manually stored blackboard context
remain available.  Read the ordered archive with
`gptel-runner-continuations`; each entry includes the preceding goal, terminal
state, restart mode, observation, and saved workflow results.

Budget use is cumulative by default.  Add capacity as above, or reset consumed
accounting while keeping the configured limits:

```elisp
(gptel-runner-continue my-run "Address my follow-up findings"
                       :reset-budget t)
```

Resetting and increasing may be combined.  Unlimited limits stay unlimited.
An optional `:callback` applies to the next terminal transition.  In the
dashboard, select a finished run and choose `? c`. Enter a revised goal or
press `RET` to keep the current one. Enter any extra context entries one at
a time, then submit an empty entry. These entries are appended to the run's
existing context for subsequent agent calls. Choose whether to keep, reset,
or increase the budget. The background menu offers a budget reset, with
`? b` available separately to increase limits.

If a repeat reaches `:max` with `:until` still false, the repeat fails with
`iteration-budget` and an enclosing sequence skips its remaining steps.
The local dashboard shows the repeat limit on the failed run. Press `? b`
to add iterations and optionally increase the run budgets at the same time.
From Lisp, use `gptel-runner-extend-repeat` to keep the saved history.

```elisp
(setq my-run
      (gptel-runner-start 'implement-review
                           :goal "Revise the implementation"
                           :allow-writes t))

(gptel-runner-extend-repeat
 my-run 'review-cycle 3
 :additional-calls 6
 :additional-requests 8)
```

`gptel-runner-start` returns the run object, so keeping it in a variable is the
most direct option.  Both extension functions also accept the string ID shown
in the dashboard:

```elisp
(gptel-runner-extend-repeat "run-5" 'review-cycle 3)
```

Use `(gptel-runner-run-id my-run)` to obtain an object's ID,
`(gptel-runner-find-run "run-5")` to retrieve a session-local run object, or
`(gptel-runner-list-runs)` to inspect all retained runs.  A snapshot must be
loaded before its run ID becomes available in a new Emacs session.

The third argument adds to the exhausted repeat limit for this run only; it
does not modify the registered workflow or other runs.  Iteration numbering
continues from the previous limit, and new `review-history` entries are
appended to the existing list.  Existing request and call budgets remain
charged.  Use `:additional-requests`, `:additional-calls`, or
`:additional-duration` when a finite run-level budget also needs more room.
An optional `:callback` is invoked at the extended run's next terminal state;
the callback already invoked for the original failure is not called again.

### Saving a session and resuming overnight

Use `M-x gptel-runner-save-session` for an explicit save or `:persist t`
for automatic checkpoints. All node chats, child discussions, and delegated
worker transcripts belong to their run, including while automatic saving
is off. Look them up in the runner dashboard. On a node row, `? v` opens
its chat and `? j` shows its child transcripts. On a run row, `? j` includes
children from every node. Saved discussion transcripts and worker diagnostic
text are available after reopening the run. New agent work is scheduled by
the owning workflow.

After opening a session, select its run row and press `?` for these actions.

| Action | When to use it |
| --- | --- |
| `r` Resume | Continue a paused run from its unfinished step, keeping completed nodes. |
| `t` Retry checkpoint | Retry unsuccessful work in the same entry with the same goal, keeping completed steps. |
| `c` Continue with goal/context | Revise the goal or add context in the same entry. An unsuccessful run resumes at its checkpoint. A successful one starts a full cycle with its existing chats. |
| `R` New run from start | Start at the first node with a new entry, fresh chats and fresh budget counters. The original run stays available. |
| `K` Abort / Cancel | Stop an unfinished run and record its cancellation. |

From Lisp, `(gptel-runner-rerun run)` returns a new run. It uses the same
workflow, current goal, workspace, initial inputs, context and configured
limits. Files already changed in the workspace stay changed. Each run has
its own decisions, results, history and snapshot. Old local snapshots lack a
separate record of launch inputs. For those, the runner excludes declared
outputs and internal state and treats remaining manual values as inputs.

Use `(gptel-runner-job-rerun invocation)` for a new background invocation.
It uses the job revision captured for that run and leaves the schedule alone.
For scripts that need the former in-place behavior, use
`(gptel-runner-rerun run :in-place t)` or the existing worker command
`(gptel-runner-job-command invocation 'rerun)`. Both archive the previous
cycle in `gptel-runner-continuations` and reuse its chats and decisions.
In that mode, `:reset-budget nil` keeps consumed counters.

Persistent runs use a named workflow. Explicit node IDs make saved work
easier to inspect. For generated IDs, recovery matches the workflow's node
layout against its checkpoint. Add `:persist t` to the workflow defaults or
start call:

```elisp
(gptel-runner-defworkflow durable-handoff (:persist t)
  (gptel-runner-sequence
   :id 'durable-handoff-sequence
   (gptel-runner-agent-step
    :id 'investigate :agent 'researcher :prompt #'research-prompt
    :save-as 'findings)
   (gptel-runner-agent-step
    :id 'implement :agent 'implementer :prompt #'implement-prompt
    :save-as 'report)))

(gptel-runner-start 'durable-handoff
 :goal "Implement the requested change"
 :workspace (project-root (project-current t))
 :allow-writes t)
```

Safe checkpoints are written atomically beneath
`gptel-runner-snapshot-directory` (by default
`~/.emacs.d/gptel-runner/snapshots/`).  Automatic checkpoints are coalesced
until the run has been quiet for `gptel-runner-checkpoint-delay` seconds
(five by default), then serialized and written in short event-loop slices.
Manual saves, pauses, and terminal transitions bypass that delay, but still
return after queueing the write.  A `snapshot-saved` or `snapshot-error` event
reports its eventual result; `gptel-runner-store-save-status` returns `clean`,
`pending`, `writing`, or `error` for programmatic status checks.  Normal
interactive Emacs shutdown flushes pending writes and retries failed saves.
If snapshots remain unsaved, exit is canceled with the affected paths and
errors; resolve the save problem and try exiting again.  Forced `kill-emacs`
and batch exits only attempt a best-effort flush, without prompts or vetoes.
These exits, or an abnormal exit, can lose the latest queued progress.

Pause the entire process with `M-x gptel-runner-pause-run` from a worker, or
choose `P` from the dashboard action menu.  The active-duration clock stops
immediately while the snapshot finishes asynchronously.

After restarting Emacs, load the same workflow and agent definitions, then:

```elisp
(setq my-run
      (gptel-runner-load-run
       "/path/to/run-12.snapshot.el"
       (lambda (run)
         (message "Restored run: %s" (gptel-runner-run-state run)))))

(gptel-runner-resume-run my-run "Please prefer the smaller public API")
```

Alternatively, choose `l` and then `r` from the dashboard action menu.

Version 4 saves node conversations, child transcripts and workflow progress
together. Visiting a node opens its editable chat with its saved settings,
assistant and tool responses, and unsent draft. Ordinary node chats use
gptel's saved-chat format even when gptel-agent is loaded. You can reopen
their checkpoints and exported chats with gptel alone. Runner can also read
ordinary node chats written by earlier versions using gptel-agent's version
1 record format.

The archive records the backend and model, selected tools and their categories,
tool-use and confirmation settings, streaming preference, and request
parameters. A saved `nil` keeps tool use or streaming disabled even when the
receiving Emacs enables it by default. The receiving Emacs uses its own
registered backend and tool implementations.

When a chat uses a function-valued system prompt, the checkpoint captures
its text and any example turns. Feedback after recovery uses those saved
instructions, including chat-local overrides. Chats that use gptel-agent
delegation or depend on a gptel-agent tool policy still require the
corresponding agent support.

Older gptel-agent checkpoints sometimes stored only the preset name for a
function-valued system prompt. When that name matches the registered
workflow node's preset, Runner can use its current directive function,
including one inherited from a parent preset. Explicit saved instructions
take precedence, including an empty or disabled prompt. The exact historical
text of an omitted directive or chat-local override is unavailable. If the
function was removed or changed, set the desired system prompt in the node
chat before sending feedback.

The runner keeps exclusive ownership even with global
`gptel-agent-session-mode` enabled. The global agent session browser is for
independent agent chats. Use `M-x gptel-runner-open-session` to recover
pipeline work, including chats waiting for human feedback.

Saved history remains readable if an original context file or workspace was
removed. Resuming or rerunning work checks the inputs and workspace of each
node that executes; completed nodes need no original files to be retained.

Indirect buffers of node chats and child transcripts open as read-only views.
Send requests from the base chat. Closing a view leaves its live work running;
if you explicitly unlock and edit shared text, the base run saves those edits.

Versions 2 and 3 still open with the data they originally recorded. Version
3 includes saved node chats. Child transcripts are available once captured
by a version 4 checkpoint.
Sessions saved before tool handoffs keep response completion when reopened.
New checkpoints include the inter-node messages and the outstanding
question, so a resumed reply can return to the agent that asked for it.

Use `gptel-runner-node-result` to read a completed node's output after
restoration, or keep using named blackboard entries with `:save-as`.
All outcome values and blackboard entries in persistent runs must be readable
Lisp data; buffers and processes cannot be serialized.  An unreadable outcome
produces a `snapshot-error` naming the node and leaves the prior snapshot
intact.  Recorded decisions use the reserved
`gptel-runner-decisions` blackboard key, so they are preserved by the same
snapshot mechanism.

Completion callbacks and live provider processes are not serializable; supply
a new callback to `gptel-runner-load-run`.  Calls consumed before pausing remain
charged to call and request budgets.  Version 1 snapshots are not accepted.
Snapshot files have mode `0600`, but outcomes and blackboard values can contain
prompts, outputs, tool results, and secrets; protect and delete them as sensitive data.

Run options include `:driver`, `:completion`, `:max-requests`, `:max-calls`,
`:max-concurrency`, `:max-duration`, `:allow-writes`,
`:allow-unconfirmed-tools`, `:auto-approve-tools`, `:decision-memory`, `:context`,
and `:persist`.
Workflow defaults are used when an option is not provided.  A function passed
as per-run `:context` must be readable Emacs Lisp data for persistent runs, so
prefer a named function there.  `:decision-memory` is the
exception whose package fallback is `t`; use an explicit nil value to opt out.

<a id="background-jobs-and-macos-schedules"></a>

## Background jobs and schedules

A job specifies a named workflow, an initialization file for a fresh worker
Emacs, start arguments, and an optional recurring schedule. Register jobs and
apply schedules from your Emacs Lisp configuration. Put the workflow and its
agent definitions in the worker's initialization file, which loads on every
invocation.

Each invocation runs in a separate `emacs -Q --batch` process.  Parallel nodes
still execute concurrent agent requests inside that worker.  Your ordinary
Emacs reads the durable history and sends commands; it never takes ownership
of the worker's executable run.  Connecting another `emacsclient` to your
ordinary Emacs server would share its process and would not provide this
isolation.

### Register a job from Emacs Lisp

The bundled example runs two fake agents in parallel, saves both results, and
publishes a report file. With the checkout on `load-path`, evaluate this
definition in your editor or include it in your Emacs configuration.
[Example workflow](../examples/background-jobs.el)

```elisp
(require 'gptel-runner)

(gptel-runner-register-job
 "parallel-example"
 :name "Parallel example"
 :workflow 'background-example
 :init-file (expand-file-name "examples/background-jobs.el"
                              (file-name-directory (locate-library "gptel-runner")))
 :preload-features nil
 :arguments '(:goal "Demonstrate a background pipeline"
              :inputs ((subject . "my project")))
 :schedule '(:interval 3600))
```

The first argument is a stable string ID made of letters, digits, hyphens,
or underscores. Registering a new job requires
`:workflow` and `:init-file`. The display name defaults to the ID.
Re-evaluating the definition updates the same job and returns its saved
record. You can update individual top-level properties in later calls.
Supplying `:arguments` replaces the entire argument plist.

```elisp
(gptel-runner-register-job "parallel-example" :name "Project report")
(gptel-runner-job-get "parallel-example")
```

Registration saves the definition. To start one invocation now, evaluate the
following form. To enable recurring triggers, use `gptel-runner-job-schedule`.

```elisp
(setq my-invocation (gptel-runner-job-run "parallel-example"))
```

In `M-x gptel-runner-show-jobs`, select a job and press `?` or `RET` for
its menu. Use `r` in the menu to start it and `R` to visit the run dashboard.
The following shortcuts also work directly on a job row.

| Key | Action |
| --- | --- |
| `x` | Delete this job's saved definition and schedule after confirmation. Existing workers continue and their history stays available. |
| `C` | Clear this job's finished runs from the run dashboard after confirmation. Active runs stay visible, including paused workers. |

Cleanup uses the job ID, so jobs that share a workflow can be cleared
independently. Saved results and chats stay on disk. Use `C-u C` to delete
the cleared runs' recovery checkpoints as well.

#### Worker packages

New jobs preload `gptel` before the job's `:init-file`, even when the
editor has `gptel-agent` installed. For a workflow that uses the companion
package's presets or tools, request it explicitly when registering the job.
For an existing job, you can update just this setting.

```elisp
(gptel-runner-register-job "code-review" :preload-features '(gptel gptel-agent))
```

With that list, each worker loads both packages and calls `gptel-agent-update`
before the init file runs, including on checkpoint recovery. The init file
can then override presets and register the agents used as pipeline steps.
If it changes `gptel-agent-dirs`, call `gptel-agent-update` there to discover
the additional definitions. For a standalone or fake-driver job, use
`:preload-features nil`. To choose a default for new jobs, set
`gptel-runner-job-preload-features` to a list. Its default of `auto`
selects `(gptel)`.

By default, the worker discovers current package versions at startup in the
editor's saved package.el directories. It honors version holds and disabled
packages from the editor's `package-load-list`. If an editor path names a
subdirectory such as `lisp/` inside a package, the worker looks for it in
the selected version. A package-vc install can also declare its Lisp
directory through its autoload file. If a requested package or one of its
declared dependencies needs that directory, the worker activates it on
demand. Package directories, Straight builds, and local checkouts retain
their order on the editor's captured `load-path`. To give
another checkout precedence, set `gptel-runner-job-load-path` before saving
the job.

```elisp
(setq gptel-runner-job-load-path '("~/projects/gptel/"))
```

An explicit job `:load-path` replaces automatic discovery. Supply a list of
library directories, including any required dependencies, or use nil to
leave the batch worker's initial search path in place. Job updates preserve
saved bootstrap settings. To recapture the package directories, holds, and
local paths for an existing job, evaluate this in your configured editor.

```elisp
(gptel-runner-register-job "code-review" :load-path 'auto)
```

Older jobs saved the resolved preload list without recording how it was
chosen. Workers honor that list, so an existing job may still require
`gptel-agent`. To use ordinary gptel presets on future invocations, update
the job once. Resuming an existing invocation uses its own saved settings.

```elisp
(gptel-runner-register-job "daily-summary" :preload-features '(gptel))
```

Workers keep existing library paths from older jobs and can locate a
replacement for a removed package version in the same package directory.
Invocations saved before jobs had bootstrap settings continue to load their
packages from their own init file. A missing required preload or dependency
produces a `startup-error` in the invocation history before the init file runs.

The `:init-file` is trusted Emacs Lisp loaded **inside the worker**. Keep it
at a stable path so removing an old package version leaves it available. It can
focus on credentials and backends, runner agent registrations, and the workflow.
Agent steps use the gptel driver by default. To select a custom driver, set
`gptel-runner-default-driver` in the init file. The worker
does not load your normal Emacs initialization or inherit live variable
values, backend objects, or interactive hooks from the editor.  Keep window,
keybinding, and interactive session setup out of the job init file.
Workers disable automatic native compilation and trampoline generation, so
starting a scheduled job does not require a compiler toolchain or update the
interactive editor's native compilation cache.  Already installed native
code can still run.  Tools must support headless execution; direct native
calls to input primitives cannot always be intercepted by Lisp input guards.
Durable jobs use named workflows and the same node ID matching as local
checkpoint recovery.

Optional job `:emacs` names an absolute executable path; saving captures the
current Emacs executable by default.  `:environment` is an explicit alist of
environment variable names and string values, for example
`'(("PATH" . "/opt/homebrew/bin:/usr/bin:/bin"))`.  A scheduler does not inherit
your interactive shell setup, so use absolute tool paths or configure `PATH`
in the job/bootstrap.

### Inputs, workspaces, and outputs

The start option `:inputs` accepts an alist or hash table and initializes the
blackboard before any prompt or node executes.  Read values using
`gptel-runner-get`; continue saving outputs with `:save-as` or
`gptel-runner-put`.  Inputs and durable outputs must be readable Lisp data.

Workflows can define a default `:workspace`.  An explicit start argument takes
precedence, and existing per-node overrides still resolve against the selected
run workspace.  Saving a job captures its `:base-directory`, so the directory
from which the scheduler starts Emacs cannot change file resolution.  Leave
`:arguments :workspace` absent to use the pipeline's default, including when
the pipeline is defined only inside the worker initialization file.  Relative
defaults resolve against the captured base directory.
The job layer does not create Git worktrees or copy working directories.
An agent editing these shared directories changes the same files your normal
Emacs visits.  Processes also share CPU, memory, and network resources.

History contains each agent's result, the run's saved values, transcripts,
events, errors, and logs.  A pipeline can publish any number of named files:

```elisp
(gptel-runner-publish-artifact run "report" "/tmp/report.txt" "text/plain")
```

The same publication API works locally. It copies the file into private managed
storage; later changes to the source file do not change that historical output.
Use `gptel-runner-write-artifact` to publish text directly, and the shared
output, node outcome, and artifact readers above to inspect the invocation.
Snapshot recovery data stays separate from inspection history.  Existing v2
snapshots and session-local run IDs remain supported; external identities also
include the invocation and worker generation to avoid cross-process collisions.

### Inspect and control background work

The dashboard displays background invocations alongside local runs. Press
`RET` on a node with pending tools to review its requests in the worker
controls. On a successful run or its last call, `RET` shows the final
text result when available. Large saved call and output records over
256 KiB open directly as read-only text. Other agent rows open the
published conversation.
You can always open a published chat with `? v`. The header says
**Local chat copy**. You can send follow-ups in this copy, and its edits stay
in your Emacs. To revise the answer used by the workflow, follow **Worker
controls** or use `? w` in the background dashboard. From there, **Feedback**
asks the worker for a revision and **Accept** returns its answer to the
workflow. Older invocations still open their saved text transcripts.

Use `? w` for the worker controls on any background run. The panel links to the node chats,
shows pending tool requests, and sends actions to the owning worker.
Use `? m` on the run or node row to read its published handoffs, questions,
and replies. From a running node, `? S` sends steering to the live worker.
Use `? E` or the worker panel's **Edit instruction** and **Remove instruction**
buttons to change pending instructions. Each edit applies to the displayed
instruction only. If another tab edits it, or if the worker has already
sent it to the model, refresh the queue before making another change.
From a waiting node, `? f` sends feedback to its worker.
Use `n` and `p` to move between nodes, `TAB` to move between buttons, and
`q` to return to the dashboard.

Press `RET` or `? y` on a node with pending permissions. Its panel shows
the tool arguments for each request, including those from child conversations.

| Scope in the node panel | Approve once | Deny and let the agent continue |
| --- | --- | --- |
| Request at point | `y` | `d` |
| Requests in the active region (set the mark with `C-SPC`) | `y` | `d` |
| All pending requests shown for this node and its children | `a` | `D` |

The worker applies each decision to the selected request IDs. Denial
returns a rejection to the requesting conversation.
Choose **Reject & cancel node** to stop the owning node and its children.
The panel shows submission receipts and worker errors. Use `? h` for the
full receipt history, `? v` for the node's chat, and `? j` for child transcripts.

For outside-directory file requests from `gptel-agent`, choose **Approve +
remember folder** on an individual request to remember just the displayed
directory tree. **Approve all + allow outside paths** (`A`) grants access to
all outside paths in the conversations owning those requests. Other nodes and
future children keep their own permissions.
Ordinary tool confirmations, project instruction checks, and file reviews remain
active.  **Revoke outside access** restores per-operation approval.  These grants
also end on pause, completion, restart, or a working-directory change and are
never saved in recovery checkpoints.

The background `?` menu also provides `x` to forget the selected invocation
(or the invocation owning the selected call), `X` to forget the selected
workflow's background history, and `C` to clear all finished background runs.
`:` opens the full command chooser.  Cleanup hides these entries across
dashboard refreshes and Emacs restarts while preserving results, transcripts,
artifacts, and recovery checkpoints.  With a prefix argument, cleanup also
deletes the corresponding recovery checkpoints.  Job definitions and schedules
remain installed; `X` is limited to background history and `C` leaves local
runs alone.  Use the classic menu to clean up local runs.

Cleanup is disabled while workers are alive, including paused workers, or
their launch status is uncertain.  Cancel active background runs and wait for
their workers to stop first.  Interrupted runs can be forgotten when their
worker is confirmed dead.  Saved history remains accessible through
`gptel-runner-invocation-list` and the inspection APIs; resuming, retrying, or
continuing a forgotten invocation starts a new worker generation and makes
it visible again.  Programmatically use `gptel-runner-invocation-forget`.

The programmatic control interface is:

```elisp
(gptel-runner-job-command my-invocation 'pause)
(gptel-runner-job-command my-invocation 'resume
                          '(:feedback "Prefer the smaller implementation."))
```

Commands are data records with durable receipts.  The worker validates the
operation, target generation, and current state before applying a command.
At startup the worker processes queued commands in submission order before
starting workflow steps. A queued pause holds the first step until resume.
A queued cancellation leaves the body unstarted and honors an explicit
`:on-cancel 'finalize` cleanup.
If a receipt was saved and the command fails to reach the worker's inbox,
the receipt records `rejected` and the submission error. Once the command is
published, submission returns its receipt even if lock cleanup reports an
error. On startup and before exit, the worker also rejects queued receipts
left without a command file.
A receipt marked `indeterminate` means processing began and the command
may already have taken effect. Check the run before retrying it.
For a call with `:steering-pending`, read `:steering` from
`gptel-runner-invocation-call` to get its queued `(ID . TEXT)` pairs.
Send `steer-edit` with `:call-id`, `:call-epoch`, `:generation`,
`:steering-id` and replacement `:text`. Omit `:text` to remove that
instruction. The worker rejects expired IDs. Feedback commands also
accept `:generation` to reject replies to a superseded turn.
One-time approvals authorize only the exact request IDs displayed in the
panel, even when submitted as a group; stale approvals cannot authorize a later
tool call.  The separate outside-path option explicitly grants future file
access using gptel-agent's scoped approval API.  The `deny` command takes
`:call-id`, `:call-epoch`, `:generation`, and a list of `:interaction-ids`.
The `reject` command cancels the owning call. Background workers follow
the configured tool confirmation policy.
The `auto-approve-tools` command changes one live invocation. Supply
`:enabled t` or `:enabled nil`, `:run-epoch` from the invocation's `:epoch`,
and the invocation's `:generation`. The saved job stays unchanged.

Pipeline agent presets can include `Agent`, `Discussion`, and
`DiscussionControl` from `gptel-agent`.  The runner applies the preset's prompt
transforms so these tools receive their request-local dispatchers and allowed
agent definitions.  This works in local runs and isolated job workers.

When `gptel-agent-preset` is defined, Runner captures its value in the
launching buffer for the whole run. A node's `:backend` and `:model` select
the node's own model. Its `Agent` calls use the shared subagent preset by
default, even after the launch buffer closes or a `let` binding ends.
A node preset can set `:agent-preset` to a different preset or to `nil`.
Per-worker settings and explicit `Agent.model` choices still take precedence.

The shared preset stays in memory. Loading a checkpoint takes the default
from the Emacs session loading it. For isolated jobs, configure
`gptel-agent-preset` in the worker's init file.

Delegation requires a gptel-agent version providing
`gptel-agent-supervise`, `gptel-agent-supervision-stop`,
`gptel-agent-supervision-retry`, and
`gptel-agent-supervision-request-live-p`. If a node requests delegation
and supervision is unavailable, Runner reports the missing support before
sending the request. Ordinary gptel presets also work with an older or
partially loaded gptel-agent. When supervision is available, gptel-agent
tracks descendants and deferred wakeups through one supervision handle per
node invocation. Runner supplies approval and state callbacks and schedules
and retries the root request.

With the updated gptel-agent, a transport retry keeps completed background
worker reports that were waiting for delivery. It cancels workers still
running under the failed request and passes their cancellation notices to
the parent. The retry does not relaunch those workers.

A runner-owned request waits for its active discussion turns, nested
discussions, and queued discussion follow-ups before completing.  Idle
discussions do not hold the node open.  `Agent` workers, including workers
started with `background: true`, also finish before their owning request.
An explicit `DiscussionReport` resumes the parent for synthesis; an ordinary
child reply remains local, so ask for a report when its findings must affect
the node's result.  Silent child completion releases the held parent answer.
Killing a live subagent buffer and confirming cancellation sends one
cancellation result to the parent. Pending approvals for that worker expire.
Other workers can continue, and late tool results from the cancelled
worker are ignored. Closing a window only hides its buffer.
Cancelling or pausing a node stops its discussions and subagents.  Ordinary
gptel conversations outside a runner retain their independent discussion
behavior.

In jobs, tool confirmations from subagents and discussions appear as pending
interactions on the owning node.  Each includes its source buffer, tool names,
and arguments; several children can await approval simultaneously.  Approve
or deny them through the node panel. Each child receives its own tool
results or denials.
Replies to cancelled, completed, or superseded requests cannot run tools.

With a gptel-agent version providing `gptel-agent-supervision-answer-questions`,
the bundled Agent, Plan and Ask presets can ask questions in background jobs.
When an agent finishes collecting a batch, open the node row with `RET`.
Under **Questions from** the requesting conversation, choose **Answer questions**.
Select a suggested choice or enter free text for each question in order.
**Cancel questions** dismisses that batch and lets its agent continue.
Other children's questions and tool approvals have their own controls.
Foreground chats use the usual gptel-agent question form. Separate interactive
file reviews still require their own headless adapter.

For programmatic replies, use an entry of `:kind question` from the
invocation's `:interactions`. Pass its `:epoch` as `:call-epoch` and its
`:id` as `:interaction-id` when submitting the answers.

```elisp
(gptel-runner-job-command
 invocation 'answer
 (list :call-id (plist-get batch :call-id) :call-epoch (plist-get batch :epoch)
       :generation (plist-get batch :generation) :interaction-id (plist-get batch :id)
       :answers '("Small" "Include archived files")))
```

Supply one nonblank string per question. Use `cancel-questions` with the same
identifiers to dismiss the batch. Both commands return a receipt.

Nested work is supervised inside the node, not registered as additional
pipeline nodes or separately charged against the runner's call/concurrency
limits.  Crash recovery restarts unfinished nodes rather than restoring live
child callbacks.

The `background-example-feedback` workflow from the same initialization file
stops after synthesis.  Create a job using that workflow, inspect the final
call, and accept a result from the dashboard to release the pipeline.  Real
gptel workers also support sending feedback to the retained conversation
before accepting its new response.  Tools which directly read a synchronous
minibuffer cannot automatically become remote conversations; they need an
asynchronous input adapter and otherwise report an unsupported-input error.

Workers remain alive while paused or waiting for feedback/approval.  Existing
duration semantics apply: pausing a whole run stops its active-duration clock;
waiting for call feedback or approval continues to consume a configured run
duration limit.  Closing the dashboard neither accepts input nor stops work.
After a terminal exit, retry/continue starts another worker from the checkpoint
within the same invocation history.  A crashed worker loses live callbacks;
explicit recovery restarts unfinished nodes and old interactions are invalid.

Only one invocation of a job is active at a time.  Overlapping triggers are
recorded as skipped rather than queued.  Different jobs may run concurrently;
background calls declared as writers coordinate access to the same canonical
workspace.  This is orchestration, not a filesystem security boundary.

### Run a registered job from a shell

The `run` command executes a saved job directly. On a Linux system without
a systemd user manager, you can also use this command in your own crontab.

```sh
/absolute/path/to/emacs -Q --batch -L /path/to/gptel-runner \
  -l gptel-runner-jobs -f gptel-runner-jobs-batch-main -- \
  run JOB-ID --root /absolute/path/to/job-store/
```

Use the string ID passed to `gptel-runner-register-job` or the `:id` of an
existing saved definition. The default store is
`~/.emacs.d/gptel-runner/jobs/` unless `gptel-runner-job-directory` is changed.
`run` keeps that Emacs process alive until the pipeline finishes, including
human-input waits.  It returns exit code `0` for success or a skipped duplicate,
`1` for another terminal pipeline outcome, and `2` for startup or persistence
failure. The command runs independently of an interactive Emacs server.

On Linux and macOS, the `trigger JOB-ID --root STORE` command dispatches through the
detached launcher and returns after the worker has adopted ownership.  That
handoff prevents a short-lived trigger from releasing its reservation too
early.  If worker startup times out, the exact worker service is stopped before
the reservation is released.  If stopping cannot be confirmed, the invocation
remains visibly uncertain and its reservation stays held until absence is
confirmed; it is not silently retried.

If the launcher exits before adoption, history shows the reservation as
interrupted. On jobs-view refresh, Runner closes it as
`startup-error` only after confirming the exact worker service is absent and
rechecking ownership under the adoption locks. It can then be forgotten even
without a checkpoint. Workers carry their launch epoch so a delayed
child cannot adopt a newer generation. Loaded services, failed probes, and
live or unknown owners stay protected. New reservations record their launcher;
custom launchers and legacy records without evidence from the current scheduler
remain protected because Runner cannot establish whether they have a pending
detached worker.

<a id="schedule-a-registered-job-on-macos"></a>

### Schedule a registered job

On Linux, Runner uses `systemctl --user` to install a timer and
`systemd-run --user` to launch each worker. You need systemd 240 or newer
and a running user manager. Run `systemctl --user list-timers` from your login
session. Unit files live in `$XDG_CONFIG_HOME/systemd/user/`, which defaults
to `~/.config/systemd/user/`. To run jobs after logging out, the user
manager must stay active. On systems that allow lingering, enable it for
your account with `loginctl enable-linger`. [loginctl manual](https://www.freedesktop.org/software/systemd/man/latest/loginctl.html)

On macOS, Runner installs a LaunchAgent in the current user's `gui/<uid>`
domain. Its property list lives in `~/Library/LaunchAgents/`.

On Windows, Runner uses the built-in `schtasks.exe` to register a task that
runs while you are logged in. The task starts a batch Emacs directly and
uses the job definition in your store. Manual runs and checkpoint restarts
launch a detached Emacs.

Install the hourly rule from the definition above with
`gptel-runner-job-schedule`. Supply a rule as the second argument to save
and install a different schedule in one call.

```elisp
(gptel-runner-job-schedule "parallel-example")

;; Change the trigger to 09:00 every Monday.
(gptel-runner-job-schedule "parallel-example"
                           '(:calendar ((:weekday 1 :hour 9 :minute 0))))
```

After changing a registered job's `:schedule`, call
`gptel-runner-job-schedule` to apply the new rule. A schedule installed by
an older Runner may still start Emacs with a path to that version's install
directory. Call `gptel-runner-job-schedule` once from the updated Runner to
replace that command, using the saved rule. To stop future triggers,
remove the installed schedule with the following call. The saved rule stays
available to reinstall, active workers continue, and run history stays on disk.
Both `gptel-runner-job-schedule` and `gptel-runner-job-unschedule` accept a
job ID or saved record and return the updated record.

```elisp
(gptel-runner-job-unschedule "parallel-example")
```

To retire the job entirely, call `(gptel-runner-job-delete "parallel-example")`.
This removes its definition and schedule and preserves its invocation history.

Intervals are measured in seconds. For example, `(:interval 900)` runs
every 15 minutes. Calendar times use the machine's local time zone.

- On Windows, intervals can range from one minute to 31 days in whole minutes.
  A calendar schedule accepts up to 48 rules. Use an explicit `:hour` and
  `:minute` for a daily rule, and add `:weekday` for a weekly rule.
- On Linux and macOS, intervals accept any positive integer. Calendar rules
  can use `:minute`, `:hour`, `:day`, `:weekday`, and `:month`. Omitted fields
  are wildcards. If a rule specifies both a day of the month and a weekday,
  either can match.

On all three platforms Monday is `:weekday 1`, and Sunday is `0` or `7`.

For a one-time run, set a timer in Emacs and keep that session open until
it launches the job. This example starts the registered job in two hours.

```elisp
(run-at-time "2 hours" nil #'gptel-runner-job-run "parallel-example")
```

Run history stays in the job store after workers exit. Inspect the job's
`:scheduler` property for the last installation result, or press `? i` on
its row in the jobs view for diagnostics from the scheduler.

User LaunchAgents require the login session.  Calendar triggers missed while
the Mac sleeps coalesce into one trigger on wake; interval triggers can be
missed. Jobs do not run while the machine is powered off. See Apple's
[scheduled jobs guide](https://developer.apple.com/library/archive/documentation/MacOSX/Conceptual/BPSystemStartup/Chapters/ScheduledJobs.html)
and [LaunchAgent lifecycle documentation](https://developer.apple.com/library/archive/documentation/MacOSX/Conceptual/BPSystemStartup/Chapters/CreatingLaunchdJobs.html).

### Configure a scheduler

Runner selects a scheduler for your operating system. To change its executable
or arguments, set the options in the Emacs session that installs the schedule.
Set the program and argument builder to `nil` to return to the platform default.

**Windows Task Scheduler.** The default executable is `schtasks.exe`, with
an empty list of leading arguments. Runner calls
`gptel-runner-windows-scheduler-arguments` to build the arguments for each
operation. You can replace the executable and keep this function. For
example, if your wrapper accepts a `--log-file` option and forwards the
remaining arguments to `schtasks.exe`, configure it in your init file.

```elisp
(when (eq system-type 'windows-nt)
  (setq gptel-runner-job-scheduler-program "C:/Tools/task-wrapper.exe"
        gptel-runner-job-scheduler-arguments '("--log-file" "C:/Logs/tasks.log")))
```

**Another scheduling tool.** Supply an executable and an argument builder
for its command syntax. These options are available on every platform in
the `gptel-runner-jobs` Customize group.

| Option | Value |
| --- | --- |
| `gptel-runner-job-scheduler-program` | Executable name or absolute path. The Windows default is `"schtasks.exe"`. |
| `gptel-runner-job-scheduler-arguments` | List of fixed argument strings, prepended to every operation. The default is empty. |
| `gptel-runner-job-scheduler-function` | A function of `(operation job command)` returning the remaining argument strings. The Windows default is `gptel-runner-windows-scheduler-arguments`. |

The builder handles `install`, `remove`, and `diagnostics`. Use
`(gptel-runner-job-schedule-id job)` for the task name and
`(plist-get job :schedule)` for its rule. For installation, `command` is the
complete action to register, starting with the worker Emacs executable. It
runs the job directly, checks its enabled flag, and records a scheduled
invocation. The editor passes each argument literally. If the scheduler takes
the action as a single command line, the builder handles that scheduler's
quoting. The Windows builder writes the executable and its arguments into a
Task Scheduler XML definition.

Runner saves the executable and arguments for removal and diagnostics at
installation. Those commands still target the installed task after an editor
restart or a configuration change. Use absolute paths for any scripts they
reference. Unschedule the job before changing scheduler or task identity,
then install it with the new settings. A removal command that succeeds for
an already-absent task also permits cleanup to be retried after interruption.

For manual runs and checkpoint restarts, `gptel-runner-job-launch-function`
defaults to `gptel-runner-job-launch-native-worker` on all three platforms.
A custom launcher receives the invocation. It can pass the list returned by
`gptel-runner-job-worker-command` to a detached process and use
`gptel-runner-job-await-worker` to wait for that worker to take ownership.

**Linux and macOS command overrides.** The native Linux and macOS backends
have their own command options.

| Platform | Option | Default |
| --- | --- | --- |
| Linux | `gptel-runner-systemctl-command` | `("systemctl" "--user")` |
| Linux | `gptel-runner-systemd-run-command` | `("systemd-run" "--user")` |
| macOS | `gptel-runner-launchctl-program` | `"/bin/launchctl"` |
| macOS | `gptel-runner-launchctl-arguments` | `nil` |

Use an absolute executable path for a wrapper outside the scheduler's search
path. Reinstall the schedule after changing the command used by an
unattended trigger.

## Semantics and safety

- Each agent node has its own conversation for the lifetime of a run. Repeats,
  semantic retries, and output repairs add turns to that conversation.
  Handoffs and replies deliver individual messages. The blackboard, artifacts,
  and prompt functions can carry additional context.
- Decision memory is run-local and append-only.  A recorded decision is added
  to prompts resolved after it was saved.  It cannot alter an agent call that
  is already running; parallel branches should converge before a decision is
  expected to constrain their downstream work.
- A writable workflow is rejected unless the start call includes
  `:allow-writes t`.  Writers sharing a canonical workspace are serialized.
- `workspace-mode` is orchestration metadata. Tool lists, argument policies
  and gptel confirmations govern the tool calls a worker can submit.
  The runner does not create isolated worktrees or enforce read-only access;
  provision separate directories and tool restrictions as needed.
- Set `:allow-unconfirmed-tools t` in `gptel-runner-defworkflow` or in
  `gptel-runner-start` to disable ordinary tool confirmations. With a version
  of `gptel-agent` that supports supervised outside reads, the node and its
  delegated workers and discussions can also use `Read`, `Glob`, `Grep`,
  and `PathInfo` on local paths outside their working directories without
  prompting. Outside edits and other file mutations still require approval.
  Pass `:allow-unconfirmed-tools nil` at startup to override a workflow's
  opt-in for one run.
- Use `:auto-approve-tools t` to accept all tool requests, including outside
  edits and child requests. This option is off by default.
- A gptel preset can select a named gptel-agent argument policy with
  `:agent-tool-policy 'mr-review`. Define the policy in trusted Emacs
  configuration loaded by the worker. Its allow and deny rules apply even
  with `:allow-unconfirmed-tools t` or `:auto-approve-tools t`, including on a
  transport retry. A chat checkpoint retains the policy names and their
  original workspace roots.
  A node chat saved before its preset gained a policy resumes with its
  saved settings. Start a new invocation to use the newly protected preset.
  For tool-based completion the runner authorizes its own request's
  `RunnerHandoff` tool. To permit follow-up questions, include
  `RunnerAskPrevious` in the argument policy. Workflow-authored Lisp steps
  execute as trusted code in the owning Emacs.
- Prefer idempotent tools. Restarting a whole step can repeat actions.
  Runner cannot undo arbitrary effects of a tool that already started.
- Request retries reuse one logical call and consume request attempts.  An
  agent-step retry creates a new call.  An implementation revision is a new
  workflow iteration.  These are intentionally separate counters.
- By default, Runner retries interruptions and HTTP 408, 425, 429 and 5xx
  responses up to twice. Local exponential backoff starts at one second
  with 20% jitter and a 30-second cap. A valid HTTP `Retry-After` delay or
  date sets a minimum. A server asking for 120 seconds gets at least that
  long, even with the default cap.
- Runner checks completion before executing proposed tools or publishing
  output. A Chat Completions stream must include a finish reason and
  `[DONE]`. Responses API requests must finish with `completed`.
  If a request ends early or a tool's arguments are incomplete, Runner
  discards uncommitted proposals and restores the
  outgoing history, including previous tool results. Token limits, content
  filters and permanent provider errors stop the call even on HTTP 200.
- `gptel-runner-network-inactivity-timeout` defaults to 180 seconds without
  incoming data, including the wait for the first HTTP headers. Data
  arriving on the connection resets the timer. Tool execution, approvals
  and retry delays do not count. Set this option to `nil` to disable the
  watchdog. The run's duration budget remains independent.
- For streamed Responses API tool arguments, Runner stops a stalled send
  after 4,096 consecutive JSON whitespace characters outside quoted strings.
  Customize `gptel-runner-stream-whitespace-limit` to change this threshold
  or set it to `nil` to disable the check. A stopped send uses the same
  retry allowance and request budget as a transport interruption.
- `:max-requests` counts each runner-owned gptel provider send attempt, including
  automatic tool rounds, discussion replies, explicit review feedback, and
  transport retries. Preparing a request without sending it consumes no
  request budget. Reaching the limit allows the current response to finish;
  attempting another send fails the call with a request budget error.
  Successful tool rounds do not consume the transport retry allowance.
  Ordinary manual chat sends and independently managed delegated child
  requests remain outside this counter; configure their own limits separately.
- Requests honor `gptel-stream`, including preset overrides and backend/model
  support, just like ordinary gptel chats.  Tool calls and reasoning can stream
  into the worker transcript; a stream ending does not finish the agent until
  gptel's tool loop has completed.
- Agent outputs must be non-empty. With tool-based completion, the message
  submitted to `RunnerHandoff` supplies the result. With `:completion 'response`,
  the final assistant response supplies it. Intermediate commentary stays in
  the transcript. A provider response that reports `tool_calls`, `tool_use`,
  or `function_call` with no tool payload is retried within the request and
  retry limits. For a missing final answer, Runner requests one synthesis
  using the conversation and prior tool results with tools disabled.
  Ordinary repairs consume a call and a request. A review correction
  uses another request within the review turn. A second empty answer
  fails the repair. A review keeps its previous answer available, and
  a synthesized reply in handoff mode still requires human acceptance.
- Checkpoints preserve chat history and the workflow’s accepted results.
  Active requests, approval callbacks, timers, and external tool processes
  end with their owning Emacs session.

## Extension points

Custom agents combine any gptel preset with a runner parser, validator,
schema, retry policy, and metadata.  Custom drivers implement
`gptel-runner-driver-start`, `gptel-runner-driver-cancel`, and optionally
`gptel-runner-driver-pause` (which defaults to stopping external work without
terminalizing the runner call) and `gptel-runner-driver-await-feedback` (which
prepares an already-completed provider transcript for human editing).  Prompt,
branch, repeat-stop, and progress-key functions receive the live run and can
read explicit blackboard values. In the driver completion callback, pass
`success` with the submitted handoff text, `follow-up` with the question for
the preceding agent, or `discussion` with a reply awaiting human feedback.
Parsers and validators remain runner-owned,
so provider schema support is a reliability hint rather than an approval
authority.

By default, custom and fake drivers consume one request per
`gptel-runner-driver-start` invocation. A driver that sends multiple provider
requests per invocation can implement `gptel-runner-driver-counts-requests-p`
and return non-nil to take responsibility for checking and charging every send,
reporting `request-started`, and terminating the call on budget exhaustion.
The gptel adapter uses this contract to avoid charging its initial send or
transport retries twice.

## Compatibility

All private gptel references live in `gptel-runner-gptel.el`.  The adapter
checks required entry points before dispatch and reports a `compatibility`
failure with actionable details.  gptel's private preset and request machinery
can change; CI checks v0.9.9.6 and uses current master as an early-warning job.
Worker requests honor gptel's pre/post-tool hooks, request-local tool cleanup,
and steering when a tool call is rejected with new instructions.

| Symptom | Action |
| --- | --- |
| `compatibility` before a call | Install supported gptel or inspect adapter/API changes. |
| Writable workflow rejected | Pass `:allow-writes t` after reviewing its tools. |
| Run is `stalled` | Inspect repeated review issues/diff and adjust the workflow or agent prompt. |
| `empty-response` | The original call and its automatic one-shot repair both returned no final answer. |
| `invalid-output` | The original and one repair response both failed validation. |
| Cancellation cannot undo a tool | Stop/undo the external tool action separately. |
| Snapshot cannot find a node | Reload the same named workflow with stable explicit node IDs. |
| Snapshot cannot be saved | Keep node outcomes, blackboard keys/values, the run goal, and per-run context readable as Emacs Lisp data. |

## Development

The package is pre-release. The project has yet to select a license for publication or MELPA submission.

```sh
make test
make compile
make checkdoc
make package-lint
make release-check
```

The integration target checks the plain gptel adapter with real state machines
and a mocked transport, including a background worker.

```sh
make integration-test INTEGRATION_LOAD_PATH="-L /path/to/gptel"
```

Include `gptel-agent` and its dependencies in `INTEGRATION_LOAD_PATH` to
run the optional delegation suite in a separate Emacs process.

To test a real schedule in a Linux or macOS login session, run the following
command with plain gptel on the load path. It installs a temporary five-second
timer, checks a worker's saved result, and removes the schedule.

```sh
emacs -Q --batch -L . -L /path/to/gptel \
  -l test/gptel-runner-native-schedule-integration.el -f ert-run-tests-batch-and-exit
```

On Windows, run the following in PowerShell to test the default scheduler
and detached launcher. The test registers a temporary task, starts it,
checks the worker's result, and removes the task.

```powershell
$env:GPTEL_RUNNER_WINDOWS_SMOKE = "1"
emacs -Q --batch -L . -L test -l gptel-runner-windows-test -f ert-run-tests-batch-and-exit
```

Live provider smoke tests are opt-in and excluded from ordinary CI.
