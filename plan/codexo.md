# codexo: Codex chat maintenance from Python

## Goal

Use a Python program running on this Mac to maintain Codex chats in the desktop
application. Ordinary ChatGPT chats are outside the scope.

The desired workflow is:

1. Select an existing chat and read its display name.
2. Send it a prompt asking it to create a handover document.
3. Wait for the document to be created.
4. Create a new chat in the same working directory with the same display name.
   Exact application Project membership remains unverified, as accepted by the user.
5. Tell the new chat to read the handover document.
6. Archive the old chat after the handover succeeds.

After the replacement's summary turn succeeds, `retire` preserves a pinned
chat's position by moving its replacement into the built-in Pinned section
immediately before the old chat. Archiving the old chat then leaves the replacement
in that position.
Unpinned chats remain unpinned. A failed pin move prevents archiving; the old
chat is archived only after the move succeeds. This uses the installed
app-server's `thread.section` and `thread/section/move` interface.

## Documented interface

[Codex app-server](https://learn.chatgpt.com/docs/app-server) is the relevant
programmatic interface. A local Python program can launch `codex app-server`
and exchange JSON-RPC messages over stdin/stdout. This is a protocol interface,
rather than a requirement to use a dedicated Python SDK.

The documented operations cover the core sequence:

| Purpose | Operation |
| --- | --- |
| Find and inspect the old chat | `thread/list`, `thread/read` |
| Read its display name | `thread.name` in the returned thread |
| Resume it and request a document | `thread/resume`, `turn/start` |
| Wait for generation to finish | Observe `turn/completed` and check success |
| Create the replacement | `thread/start` |
| Set the replacement's display name | `thread/name/set` |
| Request that it read the document | `turn/start` with the accessible document path |
| Archive the old chat | `thread/archive` |

The script asks the old chat to write `handover.md` in its project working
directory, replacing an existing file there. The file remains after retirement.
An unchanged file from a previous run is not accepted as a new handover. The
replacement is asked to read the handover and summarize the next tasks. Its turn
must complete successfully before archiving; there is no checksum verification
or independent check that the model read the complete file. The prompts are
editable as `RETIRING_PROMPT` and `NEW_CHAT_PROMPT` in `bin/codexo`.

Use `codexo retire --no-retire-prompt` to skip prompting the retiring chat
and reuse its existing `handover.md`. The file must exist and be nonempty; it
does not need to be updated during this run. The replacement still receives
`NEW_CHAT_PROMPT`, and pin transfer and final archiving follow the usual checks.

`list`, `retire`, `fix`, and `watch` list chats from all source kinds and model
providers using the state database. They list unarchived chats; `fix` additionally
limits the results to the requested working directory. With no chat ID, `retire` offers
an interactive picker with 25 chats per page, most recently updated first.
The picker shows numbered chat names by default. Use top-level `--verbose` or
`-v`, as in `codexo -v retire`, to also show chat IDs and working directories.

`codexo list` prints one line per unarchived chat in Codex sidebar project order.
Chats are newest first within each project. Unassigned chats appear last.
Use `codexo list --by-recent` to list all chats newest first across projects.
Each line shows the title, working directory, and last update time in UTC.

`codexo icons list` reports the pyproject description, GitHub description,
README heading, Codex project name, and pinned chat titles as TOML. It includes
projects with at least one pinned chat, alphabetized by undecorated project name.
When a pinned chat has no project ID, its working directory can identify the
project through a registered root or a linked Git worktree. A registered main
Git checkout takes precedence over sibling worktrees. The match must identify
a single project.

`codexo icons fix` offers numbered description and icon choices for each of
those projects when there are multiple distinct values and accepts custom
answers. A single value is selected automatically. With one description and
one icon, it only repairs pinned titles that need that icon or suffix placement.
Projects with a description and no icon prompt for a
new icon. Projects with no description are reported and skipped.
The command commits changed tracked metadata files
in the first available project root, updates the GitHub repository
description with `gh`, and renames the project and its pinned chats through the
bundled app-server over stdio. This command works independently of the desktop
bridge. It wraps the leading project name in the icon, leaving suffixes such as
`- main` and `(slight return)` at the end of the pinned chat title.
When a Desktop sidebar label needs updating, run `codexo icons fix` from an
external terminal with Codex Desktop closed. The command matches names using
Desktop's app-server project IDs, backs up the Desktop SQLite database, and
updates the matched labels in one transaction. Reopen Desktop to see them.
The file commits are local. Use `codexo icons fix --dry-run` or
`codexo icons fix -d` to make the same choices and preview the writes, including
while Desktop is open.

## Project and working directory

The user always creates chats from the application Project and never manually
changes their working directory. The intended approach is therefore to read the
old chat's recorded working directory and supply it when creating the replacement,
without asking the user to choose a directory.

An application Project and a working directory must not be assumed to be identical.
Reusing the directory does not establish that the replacement will belong to
the same application Project. The user has accepted preserving the working
directory with Project membership explicitly unverified. `retire` connects to
the desktop app's server through the bridge used by `watch`; it requires that
bridge setup. `fix` launches the desktop-bundled executable for read-only queries.
Although it exposes Project operations, `retire` does not currently
preserve application Project membership.

## Remaining verification

- Verify a complete retirement through the desktop bridge on live chats,
  including pin ordering and final archiving. A separately
  launched app-server cannot resume a chat whose writer is owned by the app,
  even when that chat is idle.
- Verify ordinary Dock/Finder launches and app-update relaunches retain the
  bridge environment. Explicit environment launches have worked; ordinary launch
  inheritance has not been established.

## Status

Implemented in `bin/codexo`, using the existing dotfiles environment's Tyro
and Pydantic dependencies. `retire` uses the desktop bridge's WebSocket connection;
`fix` launches a separate app-server over stdio. The installed protocol schema
was generated and inspected.

Run `/Users/tom/code/dotfiles/bin/codexo retire` to select a chat from paginated
app-server results, or pass a thread ID after `retire`. It preserves
the display name and recorded working directory, using configured model and
permission defaults. Run only when the old chat is idle, and leave it idle in
the desktop app throughout the handover. Retirement uses the same server that
owns the desktop chat, avoiding a second thread writer. On exit it closes its
connection and leaves the app's server running.

Add the top-level `-d` or `--dry-run` flag before the command, for example
`/Users/tom/code/dotfiles/bin/codexo -d retire`, to print the planned operations
without starting app-server, creating files, or changing chats. This mode runs
offline, so it shows placeholders for metadata and paths that a real run would
discover or create.

`fix <repo> [<repo>...]` currently reports metadata without changing it. Bare
repository names resolve under `~/code`; absolute paths also work. Each report
prints the pyproject description, first level-one README heading (without `# `),
GitHub description, Codex Project name if present, and every unarchived chat name
at that working directory. Output is TOML, with the directory name as the top-level
table and string fields `pyproject`, `README`, and `github`. The optional nested
`codex` inline table contains `project` when present and a `chats` array of strings.
`--no-codex` omits that table; querying a directory with no chats gives `chats = []`.
Icons, backticks, and differing descriptions are preserved as found. Serialization
uses the existing tomlkit dependency. Entries that are not directories are silently
ignored, including in dry-run mode. If every entry is ignored, nothing is printed
and no external commands are run.

The four sources are read independently. Any failed source is silently omitted,
including missing or invalid pyproject metadata, missing README headings, failed
GitHub lookups, and Codex failures. GitHub stderr is captured rather than printed.
Missing README values no longer produce `(missing)` placeholders. Repos with no
available information produce no table; reporting continues with later repos.
There is no pyproject requirement or Git remote precheck for reading other sources.
Codex startup or initialization failure disables only the Codex source for that
run. Multiple Projects at one directory make that directory's Codex source fail.

`fix --no-codex <repo>...` omits Codex titles and does not start app-server.
Codex interrogation is enabled by default and can be explicitly enabled with
`fix --codex <repo>...`. These flags also control which operations dry-run prints.

`fix` uses the desktop app's bundled executable at
`/Applications/ChatGPT.app/Contents/Resources/codex-cli/bin/codex`, whose installed
schema supports `project/list`. This reads Projects through app-server rather than relying on
internal desktop state files. `gh repo view` reads the GitHub description using
the repository's configured remote. `-d fix <repo>...` prints only the planned
reads, without starting app-server or contacting GitHub.

`retire` stops if Codex requests approvals, user input, or app-only tools that
this standalone client cannot supply. Missing or empty handover documents and
unsuccessful turns prevent archiving. Unless `--no-retire-prompt` is used, an
unchanged handover also prevents archiving. If failure occurs after
creating the replacement, it remains available; the script prints
its ID and the handover path so work can be recovered manually. It does not
retry, clean up chats, or continue the handed-over task automatically.

## Watch

`/Users/tom/code/dotfiles/bin/codexo watch` polls every 60 seconds by default.
Use `watch --interval 120 --prompt "hello"` to configure the interval in seconds
and the prompt. The default prompt is `hello`. The first poll runs immediately.

`watch --test` also sends `Say "test"` only to the unarchived chat titled exactly
`codexo` on idle polls without a reset. If that chat is missing or multiple chats
have that title, it skips the test prompt and logs the reason. It uses the same
interval, 60 seconds by default; use `watch --test --interval 120` to change it.
Reset detection continues
normally, and a qualifying reset sends the configured reset prompt instead of
the test prompt, with at most one turn started per poll. Test prompts use the
same idle checks and require the running app's bridge. The first test
poll runs immediately. Poll logs identify test sends in their detail field.
Use `watch install --test` to enable this in the daemon; reinstall without
`--test` to disable it.

The watcher connects to the desktop app's own server through a Unix WebSocket
bridge. Run `codexo watch install`, then fully quit and reopen the desktop app.
Ordinary Dock/Finder launches have not reliably inherited the GUI environment
setting. To explicitly launch with the installed bridge:

```sh
open --env "CODEX_CLI_PATH=$HOME/Library/Application Support/codexo/codex" \
  -a /Applications/ChatGPT.app
```

After renaming or moving the script, reinstall with `codexo watch install` and
reopen the app so the saved daemon arguments and launcher use the current path.
Include any custom interval, prompt, or test setting again when reinstalling.

Installation sets the GUI login environment's `CODEX_CLI_PATH` to an executable
launcher at `~/Library/Application Support/codexo/codex`. The login helper
restores that setting at future logins. Existing app processes retain their
old environment until restarted. Login agents have no guaranteed ordering,
so an app started automatically at login may precede the helper.

The launcher runs this script's internal `bridge` command. Main desktop
app-server launches retain the app's original arguments and environment, with
`--listen unix://PATH` added. The bridge forwards desktop stdio JSON to that
server as WebSocket messages. Auxiliary CLI commands, including version probes,
`--print-startup-config` requests (with or without `--startup-sign-out`), and
non-desktop servers, execute the original bundled CLI directly. Startup policy
JSON must reach the desktop app unchanged. The bridge
owns its server child and shuts it down when the desktop connection ends.
The private endpoint is `/tmp/codexo-UID/app-PID.sock`, where PID is the bridge
process's ID. The watcher discovers that process as a direct child of the
running desktop app. If it cannot identify exactly one bridge, it logs an
error and sends nothing. It never substitutes a separate app-server for an
idle check. A separate shared daemon is neither required nor used.

WebSocket connection setup and individual RPC requests time out after ten
seconds. Notifications do not extend an RPC deadline. Poll failures are logged
before polling continues. `retire` also uses this bridge; `fix` uses a separate
stdio connection. Watch no longer sends JSON through `app-server proxy`.

Both primary and secondary `usedPercent` values are recorded in memory. A window
qualifies when its first observed value is zero, or its most recent recorded
value was nonzero and the current value is zero. Missing windows are not treated
as zero. Either or both qualifying in the same poll causes at most one prompt.

The watcher lists unarchived local chats across every page in order of most
recent update and selects the first idle chat. Active chats, including those
waiting for approval or input, are skipped. Background terminals and servers
do not affect selection. The watcher resumes the selected chat, verifies that
it is still idle, and starts a turn with the configured prompt. If the chat
became active, it tries the next candidate. Test prompts check only the chat
titled `codexo`; activity in other chats does not block them. Activity is checked
through API snapshots, so a chat could start working between the idle check and
sending. No new chat is created.

Observations are recorded even when all candidate chats are busy or no
destination chat exists. Detected resets remain pending until a prompt is successfully sent on
an idle poll, even if usage increases before then. Multiple pending resets
produce one prompt. App closure and poll errors preserve the in-memory history
and pending reset; restarting the watcher begins a new observation history.
Every poll writes a flushed log line containing a local ISO timestamp with UTC
offset, both `usedPercent` values, idle status, and whether a prompt was sent.
The detail identifies skipped busy chats by ID and title, with their status
and active flags. A chat that becomes active after resuming is identified too.
`idle=true` means an eligible idle destination was found; it does not mean every
chat is idle. If all candidates are busy, the reset stays pending.
Idle status is checked on every connected poll, even without a reset. Values
that could not be queried are logged as `unavailable` or `unknown`, with a reason
when the app is closed, its bridge is unavailable, or a query fails. Available
partial results are retained in that poll's log; stale prior values are not used.

Daemon commands use a per-user launchd agent:

- `watch install` writes
  `~/Library/LaunchAgents/local.codexo.watch.plist` and loads it into the current
  GUI login session. The configured interval and prompt are saved as arguments.
  It starts immediately and runs at subsequent logins. Repeating installation
  replaces the saved settings and reloads both agents, unloading each first if
  it is already loaded. Removal is polled for up to ten seconds before loading
  a replacement, since `bootout` can return before teardown completes. A timeout
  stops installation with an error. No separate uninstall is needed. It also writes
  `~/Library/LaunchAgents/local.codexo.watch-environment.plist`, a RunAtLoad
  helper that runs `launchctl setenv CODEX_CLI_PATH` with the launcher's path,
  and sets that variable immediately during installation. It clears the old
  `CODEX_APP_SERVER_USE_LOCAL_DAEMON` login setting. The launcher and helper live
  outside the app bundle; app updates do not overwrite them. Updater relaunch
  inheritance still requires live verification. The quit-and-reopen reminder
  is suppressed when the running desktop app has a detected bridge process
  and its socket exists. If that check fails, installation still succeeds
  and prints the reminder.
- `watch uninstall` unloads both agents if loaded, removes both plists, and
  removes the launcher and unsets both `CODEX_CLI_PATH` and the old
  `CODEX_APP_SERVER_USE_LOCAL_DAEMON` login setting. Existing app processes
  retain their environment until restarted. A missing installation
  is an error. Either agent or plist is sufficient to count as installed.
- `watch daemon` prints launchctl status, or reports that the agent is absent
  or installed but not loaded.
- `watch restart` restarts the registered agent with its saved settings using
  `launchctl kickstart -k`. It reports an error if the service is not loaded.

Use `watch install --interval 120 --prompt "hello"` to save custom settings.
Each installation uses the supplied settings and CLI defaults for omitted options.
Plain `watch` continues to poll in the foreground. Management operations are
subcommands; the former `--install`, `--uninstall`, `--restart`, and `--daemon`
flags are no longer accepted.

Logs go to `~/Library/Logs/codexo-watch.log`. The agent runs this script using the
current Python interpreter, preserving its virtual environment. `CODEX_HOME` is
preserved when set during installation. Top-level `-d` prints the planned watch
or daemon operations without connecting, sending prompts, or installing anything.

Verification includes unit tests and live checks of the installed launcher's
startup-config response and an isolated desktop bridge. The bridge completed
its stdio handshake and accepted a second WebSocket client on the same server.
The isolated server was stopped afterward. The user subsequently installed the
daemon and confirmed repeated live test prompts in the `codexo` chat, then
disabled test mode. A user-supplied log entry from 2026-10-28 at 07:55:41 +01:00
confirmed a real reset send: primary usage was zero, `idle=true`, and
`prompt_sent=true`, targeting `cntrl (3)`. This confirms the API accepted the
prompt; the log does not establish completion of the response.

Inspect recent polls with `tail -n 30 ~/Library/Logs/codexo-watch.log`, or follow
them with `tail -f ~/Library/Logs/codexo-watch.log`. List successful reset sends,
excluding test prompts, with:

```sh
grep 'prompt_sent=true' ~/Library/Logs/codexo-watch.log | grep -v 'test prompt'
```

## Additional work beyond the prompt

None.
