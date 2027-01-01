# gptel-ui

![illustration](./img/illustration.png)

`gptel-ui` provides the optional **Atelier** reading view for ordinary gptel
conversations in plain text, Org, and Markdown. It owns chat presentation, including
conversations opened by `gptel-runner` and discussion tools. Jobs, pipelines,
their dashboards, and conversation persistence stay in `gptel-runner`.

The package requires Emacs 29.1 or newer. It can be loaded and tested without
`gptel-runner`; install gptel to use it with live conversations.

## Installation

Put this repository on `load-path` and enable the view:

```elisp
(add-to-list 'load-path "/path/to/gptel-ui")
(require 'gptel-ui)
(gptel-ui-global-mode 1)
```

The global mode follows existing and future gptel conversations. When using
`gptel-inline`, the backing chat gets the reading view and the inline prompt
keeps its own header and key bindings. Use `M-x gptel-ui-mode` to enable
the view in a single buffer, or
`M-x gptel-ui-demo` to preview the appearance without a model request.

## Reading and navigation

Atelier adds speaker labels, a comfortable reading width, section headings,
code panels, clickable file references, and expandable discussion report
metadata. Pipe tables use aligned fixed-pitch columns and wrap into labeled
rows in narrow panes. You can scroll line by line or page through a long cell
with the usual Emacs commands. Styling follows the current theme's text and
accent faces, with separate light and dark code panels.

Each assistant turn has one speaker label across its tool calls and final
answer. After aborting a reply, you can type the next prompt without adding
a speaker prefix, even if the reply stopped during reasoning.
Tool results use compact activity headers with expandable INPUT and
OUTPUT details; quotations use an italic text rail. Click a tool header or
press `RET` to use gptel's native folding. Pending approval controls retain
their existing shortcuts.

Tooltips show a short hint. Expand the tool to inspect long arguments.
For large calls Atelier shows the original input in place. `C-c C-v`
always restores the source view. Folding changes only the display, so
gptel can still include the full arguments in a follow-up request.

The header puts a clickable pending-approval count before the chat identity
and live status. It includes approvals in other chats and hidden subagent
buffers, so a busy main conversation cannot scroll the notice away. Click
the count or use `C-c ]` / `C-c [` to visit each prompt in the current window.
At the prompt, `C-c C-c` accepts and `C-c C-k` refuses using gptel's native controls.
Cycling wraps around and remains available after jumping into a subagent.
With a recent `gptel-agent`, **? 2 waiting** means two requests are waiting
for answers. Click this count or use `C-c ?` to visit the oldest waiting
batch, even in a hidden discussion. Repeat in the questions buffer to cycle
in arrival order. Visiting keeps saved answers and tool approvals unchanged.
Every chat header also shows a **●** while gptel is handling a
request anywhere in this Emacs session, including a tool call in a hidden
buffer. The marker clears when the last request or delegated agent finishes.
The compact header hides the native Prompt/model controls by default; set
`gptel-ui-header-details` to `t` to include them again.

Copying with `M-w` in the reading view skips collapsed tool blocks, including
arguments in their opening lines. Expand a tool first to copy its input and
output. Copying also omits hidden assistant prefixes and removes gptel
response properties, so pasted replies become ordinary draft text. Use
source view for an exact source copy. Cutting text retains the original
content for undoing or moving it.

| Action | Key or command |
| --- | --- |
| Open a file or web link | Click or `RET` on the reference |
| Select, copy, or edit a table | Click ordinary table text or press `RET` in the table |
| Open or choose a link inside a table | `C-c C-o` |
| Expand report details | Click or `RET` on its header |
| Read or edit the original source | `C-c C-v` |
| Next / previous conversation turn | `C-c C-n` / `C-c C-p` |
| Choose a pending decision across projects | `C-c !` or `M-x gptel-ui-next-decision` |
| Next / previous pending approval (across buffers) | `C-c ]` / `C-c [` |
| Next / previous waiting question batch (with gptel-agent) | `C-c ?` / `C-u C-c ?` |
| Accept / refuse the approval at point | `C-c C-c` / `C-c C-k` |
| Refresh the display | `M-x gptel-ui-refresh` |
| Preview locally | `M-x gptel-ui-demo` |
| Enable in one buffer | `M-x gptel-ui-mode` |

### Decisions across projects

Run `M-x gptel-ui-next-decision` from any buffer, or `C-c !` in Atelier.
Choose a target by name, project, reason and age. The oldest request is
the default. An age labeled **seen** starts when Atelier first observed
the request. Selecting a request takes you to its native controls and
leaves the decision open. Use `M-x quit-window` to return to your original
position. When a question is already visible, the picker selects its
window and leaves the conversation in place. On Emacs 31 and newer,
quitting a decision in an existing popup restores its position first.
A second quit in that popup follows its original return path.

The picker includes gptel approvals. Recent versions of Agent add waiting
questions, file reviews and discussions with held messages. Runner adds
feedback and worker requests. A prompt also visible in the native queues
appears only once. The existing approval and question shortcuts still work.
If a provider fails, you can still choose decisions from other sources.
If no choices remain, the picker names the provider it could not check.

While a chat is visible, a small clickable count shows decisions beyond
the native badges. For example, **+2 more** can mean two suspended Runner
reviews. The count checks loaded providers every 10 seconds by default.
Opening the picker always requests current data.

### File links

File references support project-relative and absolute paths, Markdown and
Org links, and line/column suffixes. Existing backtick-quoted filenames
also become links. Relative references normally resolve from the chat's
working directory.

Inside a discussion report, a location such as `Makefile:2` uses the
sender's original worktree. Atelier checks the exact event and body with
Agent, including in tables and indirect views. A path printed by the
model cannot set this directory. If Agent cannot verify the report or
the checkout has disappeared or been replaced, following a relative link
reports the unavailable worktree. This also applies to older Agent versions
that lack event verification.

### Visual plan review

With a recent `gptel-agent`, Atelier shows **Review plan** beside a completed
assistant reply’s `# Plan: Title` heading when the reply contains step headings
such as `## S1 Inspect the caller`. Org headings and restored chats work too.
Click the label or press `RET` on it to review the changes beside the chat in
WebKit when available. Use `C-u RET` to open the browser. The original plan
stays in the conversation for implementation. For older plans, select the
text and run `M-x gptel-agent-plan-review`.

### Canvas beside the chat

With a recent `gptel-agent`, a successful Canvas call can show one line
with the app title, connection state and actions. Click **Canvas** or
press `RET` on the fold arrow to inspect the native tool details. Move
forward to the title for the actions.

| Action | How |
| --- | --- |
| Reuse or open a WebKit view beside the chat | `RET` on the title or **Open beside** |
| Use the external browser, including on systems without WebKit | `C-u RET` on the title or **Browser** |
| Read a saved version without running it | **History** on a generated app |
| Open an additional view | `M-x gptel-canvas-new-view` |
| Return from WebKit to the chat | `C-c r` or `M-x gptel-canvas-return` |

The card uses Agent's lookup in the current chat and checks it again
when you act. A disconnected app has no recent browser connection.
A closed saved app opens standalone. If the card says **needs attachment**,
check the library and use `M-x gptel-agent-canvas-attach` if appropriate.
Rendering and following cards never enable tools or grant Runner access.
Use `M-x gptel-ui-refresh` to recheck status.

Ordinary folds remain available without Agent, for failed or ambiguous
calls, and for results larger than 65,536 characters. Large **inputs**
such as generated HTML can still have a card. Atelier never needs the
private launch URL or browser key.

### Tables and source text

The table editor opens just the pipe-delimited table in the same window.
Drag to select text, or set the mark with `C-SPC`, move point, and copy with
`M-w`. Press `C-c C-c` to apply edits and return to the chat, or `C-c C-k`
to return after copying or discard a draft. Typing in the editor leaves the
chat's display cache untouched until you apply the edit.

The reading view uses overlays and buffer-local settings. It does not
rewrite conversations or alter their message roles, request behavior,
saved sessions, or undo history. Disable the mode to restore the previous
buffer presentation and copying behavior.

## Customization

| Option | Default | Purpose |
| --- | --- | --- |
| `gptel-ui-width` | `100` | Preferred reading width in columns, including padding |
| `gptel-ui-table-width` | `nil` | Table width limit; `nil` fits the conversation window |
| `gptel-ui-refresh-delay` | `0.18` | Seconds between display updates while streaming |
| `gptel-ui-assistant-name` | `"Assistant"` | Label when no named response prefix is available |
| `gptel-ui-header-details` | `nil` | Include native header settings such as Prompt and model |
| `gptel-ui-attention-refresh-interval` | `10` | Seconds between header checks. Set to `nil` before enabling Atelier to hide the extra count |

Use the `gptel-ui`, `gptel-ui-tables`, and `gptel-ui-tools` customization
groups to adjust the appearance and faces.

## Moving from gptel-runner

Chat presentation previously lived in `gptel-runner-chat*.el`. Its
implementation and tests now live here, with `gptel-ui*` names. Add this
repository to `load-path` alongside runner when using both:

```elisp
(add-to-list 'load-path "/path/to/gptel-runner")
(add-to-list 'load-path "/path/to/gptel-ui")
(require 'gptel-runner)
(require 'gptel-ui)
(gptel-ui-global-mode 1)
```

Compatibility loaders in this repository still accept
`(require 'gptel-runner-chat)` and the old links, tables, and tools module
names. Existing public `gptel-runner-chat-*` commands, options, faces,
keymaps, and mode hooks remain supported. The compatibility loaders also
require this repository on `load-path`; runner alone no longer supplies the
presentation modules. Prefer `gptel-ui*` names for new configuration.
After updating the configuration in an existing installation, restart Emacs
to clear the old renderer's buffer-local state before loading the new one.

## Development

```sh
make test
make compile
make checkdoc
```

The unit tests use built-in Emacs libraries and make no model or network requests.
They check transcript and role preservation, clean copying, source-view
restoration, cross-buffer approval navigation and alerts, native tool controls
and folding, responsive tables, and link navigation.
Compilation treats warnings as errors. Override `EMACS` to choose an Emacs
executable. `make clean` removes only the package's generated bytecode.

Run the integration suite in stock `text-mode` and Org with gptel on the
load path. Add `markdown-mode` to exercise Markdown buffers as well.

```sh
make integration-test INTEGRATION_LOAD_PATH="-L /path/to/gptel"
make integration-test INTEGRATION_LOAD_PATH="-L /path/to/gptel -L /path/to/markdown-mode"
```

The tests use a mock transport for native streaming and aborts. They also
check copying, status updates, tool folds, approval controls, and mode
lifecycle. The inline prompt and outside-access tests run when you include
`-L /path/to/gptel-inline` and `-L /path/to/gptel-agent`, respectively.
Include Agent to exercise a saved Canvas and a real discussion event.
Include both Agent and Runner for scripted decisions in a separate batch
Emacs. The tests never need a model, browser or WebKit session.

```sh
make integration-test INTEGRATION_LOAD_PATH="-L /path/to/gptel -L /path/to/gptel-agent -L /path/to/gptel-runner"
```
