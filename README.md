# gptel-runner

Orchestrate dozens of gptel agents around one goal in Emacs. Use Emacs Lisp
to decide which agents work in parallel, what they pass to the next stage,
and where the pipeline pauses for your input. Follow the whole run from one
dashboard.

You can save a pipeline as a background job and run it even after closing
Emacs. Recurring jobs use systemd user timers on Linux, launchd on macOS, and
Windows Task Scheduler on Windows. You can customize the scheduler executable
and its arguments on each platform.
For example, I use a weekday schedule to review our open pull requests at
3 p.m. [Set up a background job](docs/guide.md#background-jobs-and-schedules) · [Configure a scheduler](docs/guide.md#configure-a-scheduler)

![Emacs dashboard running a 12-agent pipeline, from parallel research to the finished v2.0 release brief.](docs/media/workflow-demo.gif)

In this twelve-agent pipeline, six agents research the v2.0 changes in
parallel and four review what those changes mean for users. A writer drafts
the release brief, then an editor checks it against the original changes.
The demo uses scripted replies. [Watch the 20-second video](docs/media/workflow-demo.mp4) · [Read the pipeline](examples/release-brief.el)

## Installation

Use Emacs 29.1 or newer. For live runs, install gptel 0.9.9.6 or newer and
configure your model. You can define pipeline agents with ordinary gptel
presets. The companion `gptel-agent` package is optional. [gptel setup](https://github.com/karthink/gptel#setup)

### use-package with straight.el

```elisp
(use-package gptel-runner
  :after gptel
  :straight (:host github :repo "SamuelVanie/gptel-runner" :files ("*")))
```

### Built-in use-package (Emacs 30+)

```elisp
(use-package gptel-runner
  :after gptel
  :vc (:url "https://github.com/SamuelVanie/gptel-runner.git" :rev :newest))
```

### Manual installation with load-file

Clone the repository, then add the Elisp below to your Emacs init file.

```sh
git clone https://github.com/SamuelVanie/gptel-runner.git ~/.emacs.d/gptel-runner
```

```elisp
(add-to-list 'load-path (expand-file-name "~/.emacs.d/gptel-runner"))
(load-file "~/.emacs.d/gptel-runner/gptel-runner.el")
```

**Run the demo locally.** Type `M-: (load "examples/release-brief") RET`,
then run `M-x gptel-runner-example-release-brief-demo`. The dashboard opens
and all twelve agents run without a model connection.

**Try the browser dashboard.** Add a checkout of
[gptel-agent](https://github.com/SamuelVanie/gptel-agent) to `load-path`
for its optional local browser host. Run `M-x gptel-runner-show-canvas` to
switch between runs, follow their graphs and inspect results. For three
scripted runs, type `M-: (load "examples/browser-dashboard") RET` and run
`M-x gptel-runner-example-browser-dashboard`. The usual Emacs dashboard
remains available via `M-x gptel-runner-show-dashboard`.
[Browser setup and controls](docs/guide.md#browser-dashboard)

**Review a step in Emacs.** Press `RET` on a folded run to visit its
first pending decision. From a call row, use `? G` for the exact graph
step, `? A` to open a publication, `? D` to compare versions in Ediff or
`? B` for a single-file visual preview. The graph and preview use the
optional Canvas host.
[Inspect a step and its publications](docs/guide.md#inspecting-a-step-and-its-publications)

[Workflow guide](docs/guide.md)

## Building and testing from source

Run `make compile` for a clean rebuild. It removes Runner bytecode in the
repository root and `test/`, leaving dependency checkouts intact. Use
`make startup-test` to rebuild and run the twelve-agent demo from bytecode
in a fresh Emacs without gptel. From a clean checkout, `make release-check`
also runs the core tests and checks documentation. Compilation warnings
fail the build.

Run `node --test test/*.test.mjs` to check the bundled dashboard and
publication viewer with Node's built-in test runner.

To exercise the real gptel request handlers with simulated replies, point
Emacs at local source checkouts. CI uses gptel v0.9.9.6 and the
[companion Agent](https://github.com/SamuelVanie/gptel-agent). On Emacs
30.2, add `EMACS="emacs -L ../transient/lisp"` to both commands to build
and test with [Transient v0.7.8](https://github.com/magit/transient/tree/v0.7.8).

```sh
make compile integration-test INTEGRATION_LOAD_PATH="-L ../gptel"
make compile agent-test INTEGRATION_LOAD_PATH="-L ../gptel -L ../gptel-agent"
```

The first command tests plain gptel when only gptel is on the load path.
The second requires Agent, runs the same recovery tests with Agent loaded,
and runs delegation tests in a separate Emacs. Neither command needs an API
key or installs schedules.
