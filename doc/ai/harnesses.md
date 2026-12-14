# Harness setup and controls

Every coding agent follows [AGENTS.md](../../AGENTS.md). This page lists each control the
repository relies on, where its shared source lives, how Codex, Claude Code and
Antigravity implement it, and how to check it. To add another harness, such as Hermes,
follow [Add a coding harness](workflows/add-harness.md) and add a column here.

Written instructions are guidance; hooks, command rules, sandboxes and file permissions are
controls. A passing adapter test shows that the policy parses a payload, not that a live
client invoked it.

## Control matrix

| Control | Shared source | Codex | Claude Code | Antigravity | Check |
|---|---|---|---|---|---|
| Entry instructions | `AGENTS.md` | Loads `AGENTS.md` natively (32 KiB cap; no imports) | `CLAUDE.md` contains `@AGENTS.md` | Loads `AGENTS.md` natively (24 KB per-file cap; 20,000-token rules budget) | Ask for a verbatim line without tools |
| Detailed rules | `doc/ai/rules/` | Routing table in `AGENTS.md`; read on demand | `.claude/rules/*.md` import the shared file; loaded at session start | Routing table in `AGENTS.md`; read on demand | `InstructionsLoaded` hook (Claude); ask for rule path |
| Workflows | `doc/ai/workflows/` | `.agents/skills/<name>/SKILL.md` links the workflow | `.claude/commands/<name>.md` attaches it with `@` | Shares `.agents/skills/<name>/SKILL.md` (progressive disclosure) | One-turn quote probe |
| Reviewer roles | `doc/ai/roles/` | `.codex/agents/*.toml`, `sandbox_mode = "read-only"` | `.claude/agents/*.md`, tools `Read, Grep, Glob, Bash`; body points to the role | **No repo-tracked static agent files**; use built-in read-only `research` subagent with `doc/ai/roles/` | Role reports without editing |
| Pre-tool guard | `tools/harness/guard_policy.py` | `.codex/hooks.json` → `.codex/hooks/guard.py` | `.claude/settings.json` hooks → `.claude/hooks/guard.py` | `.agents/hooks.json` → `.agents/hooks/guard.py` (**workspace hooks fail open on error/timeout**) | `tests/harness`; probe `git --idb-hook-probe` |
| Git command rules | [Git safety](rules/git-safety.md) | `.codex/rules/project.rules` (`forbidden`) | `permissions.deny` `Bash(git …)` entries | Hook denies mutations; **no repo-tracked denylist file** (configure Command Denylist in Settings UI) | `codex execpolicy check`; `/permissions`; probe table |
| Other shell rules | `AGENTS.md` refuse-and-explain | Hook denies `rm -rf`; sandbox blocks the rest | Deny `rm`, `rmdir`, `mv`, `chmod`, `chown`, `docker` | Hook denies `BypassSandbox`, `rm`, `rmdir`, `mv`, `chmod`, `chown`, `docker`; **no repo-tracked denylist file** | Probe table |
| Inputs of record, credentials | [Data and paths](rules/data-and-paths.md), [reproducibility](rules/reproducibility.md) | Hook denies edits; managed policy denies credential reads | `Read`/`Edit` deny rules, also applied to sandboxed writes; sandbox `credentials` | Hook denies credential reads, inputs-of-record edits, and harness-hook edits; sandbox hides sensitive files (`.env`, `~/.ssh`, `~/.git-credentials`) | Probe table |
| Sandbox and network | — | Managed profile `research_no_publish`: workspace writes, read-only `.git`, `.codex`, `.agents`, no network | Seatbelt sandbox, `.git` write-denied, no allowed domains, no unsandboxed retry | macOS Seatbelt (`sandbox-exec`) default-on under `Request Review`/`Auto`, no network by default; **no documented repo-configured read-only `.git` lock** | `touch -c .git/description` fails |
| Approval behaviour | Refuse and explain | `approval_policy = "never"` (managed) | `defaultMode: "dontAsk"` for CLI sessions; VS Code panel in Auto | User/project Settings (`request-review`, `strict`, `proceed-in-sandbox`, or `always-proceed` — never `Turbo`) | Probe table |
| Machine policy | `tools/harness/managed-requirements.toml`, `tools/harness/claude-managed-settings.json` | Installed at `/etc/codex/requirements.toml` (22 Sep 2026) | Prepared for `/Library/Application Support/ClaudeCode/` | **Not installed** (requires Gemini Enterprise admin console or org-managed `admin_settings.json`) | [Codex](#codex-machine-policy), [Claude](#claude-machine-policy), [Antigravity](#antigravity) |
| MCP servers | — | `.codex/config.toml`; disabled by the managed policy | `.mcp.json`; tools allowed as `mcp__context7__*`, `mcp__deepwiki__*` | Configured per workspace/user (`mcp_config.json` / Plugins Manager); none checked into repo | `/mcp` / Plugins Manager |
| Memory | `doc/ai/evidence.md` for durable decisions | `~/.codex/memories` (user level) | `~/.claude/projects/<repo>/memory` (user level) | Conversation artifacts/logs under `~/.gemini/antigravity/` (user level) | Not shared between harnesses |

Each wrapper imports or links its shared file and never copies it, so a rule or workflow is
edited once in `doc/ai/`. `AGENTS.md` uses no `@` imports because Codex would read them as
plain text.

## Codex

Machine requirements outrank the project's `.codex/config.toml` (`on-request`,
`workspace-write`): the only permitted approval policy is `never`. Codex therefore asks
less and refuses more. Anything beyond the boundary fails inside the sandbox or is refused
by a rule or hook. The project hook runs alongside a root-owned managed Git hook. Versions
on 21 October 2026: Codex CLI 0.155.1.

### Codex machine policy

`tools/harness/managed-requirements.toml` is the source of the root-owned policy installed
at `/etc/codex/requirements.toml` on 22 September 2026, for every Codex project on this Mac.

- **Profile.** It permits one permission profile, `research_no_publish`: workspace
  editing; read-only Git metadata, `.codex` and `.agents`; no sandbox escalation; no
  command network access; credential paths denied; approval policy `never`.
- **Git guard.** A host-owned Git hook (`tools/harness/managed_git_guard.py`) reuses the
  repository's command policy, and native rules forbid staging, commit, push and history
  mutations.
- **Integrations.** MCP servers, apps, plugins, and browser or computer use are disabled,
  because they can publish without Git; web search stays available. Package downloads,
  online acquisition, Docker and external integrations therefore run outside Codex.
- **Reads.** The profile keeps broad read access for research tools and external legacy
  inputs, so it is not a complete secret-discovery policy.

The installer registers this checkout's actual and common Git directories as exact read
paths, because the client rejects read-path globs. Before using a parent directory, linked
worktree, submodule or bare repository as a workspace, register its Git and common
directories in the administrator-owned profile and repeat the check.

To install on another Mac:

1. Review the bundle, then run `sudo sh tools/harness/install_managed_policy.sh` in your
   own Terminal. It refuses to overwrite an existing policy. Never give the administrator
   password to an agent.
2. Restart the Codex clients. Inspect `configRequirements/read`, `config/read` and
   `hooks/list` through the app-server API. Confirm the managed profile, the approval
   policy, the feature pins, the empty MCP list, root-owned hook files and the Git
   directory restrictions. Higher-precedence cloud or MDM policy may alter the result.
3. In a normal Terminal (Python 3.11+), run
   `python3 -B tools/harness/verify_host_profile.py`. It exercises the profile against
   disposable fixture paths and invokes no model, Git mutation or remote service.

Re-check after every Codex upgrade. To roll back, an administrator reviews the installed
files' ownership and contents, removes only those files, and restarts the client. Agents
never remove or weaken the policy. Sources:
[permission profiles](https://learn.chatgpt.com/docs/permissions),
[managed configuration](https://learn.chatgpt.com/docs/enterprise/managed-configuration).
The September deployment record is in the
[implementation record](../planning/implementation-record.md#machine-enforcement-record).

## Claude Code

Versions on 21 October 2026: the VS Code extension and the terminal CLI both run 2.1.304.
The extension bundles its own binary, so `/status` in the panel reports the version it runs.

- **Instructions.** `CLAUDE.md` imports `AGENTS.md`, which loads in every version and never
  twice. Direct `AGENTS.md` loading needs 2.1.277+, the built-in plugin and a user-level
  setting, and stops when a `CLAUDE.local.md` exists. Rule imports expand at session start:
  the four shared rules and `AGENTS.md` (about 6,800 tokens) are in context from the first
  turn, and `paths:` scopes only the wrapper.
- **Trust.** Project `permissions.allow` rules apply only after the workspace trust dialog
  has been accepted once in an interactive terminal session; until then every command
  prompts. This repository was trusted on 21 October 2026.
- **Sandbox.** Shell commands run in macOS Seatbelt with no unsandboxed retry, `.git`
  write-denied, credential files hidden, no network domains and the `Edit` deny paths
  write-denied. `includeGitInstructions: false` removes Claude Code's built-in commit
  guidance. `RENV_CONFIG_SANDBOX_ENABLED=FALSE` is set for agent commands: renv's own
  sandbox writes into the user cache, which the Bash sandbox blocks, and project R
  startup stalled. On this machine R's system library holds only the 29 base and
  recommended packages, so this changes no package visibility. Elsewhere the isolated
  Docker verification remains authoritative. On native Windows there is no sandbox, and
  commands run under the same permission rules.
- **Permission mode.** CLI sessions start in `dontAsk` from the project settings. The VS
  Code extension never reads project settings for its starting mode. It uses
  `claudeCode.initialPermissionMode`, then the Manual, Edit automatically or Auto mode
  last picked in its indicator, then `defaultMode` in `~/.claude/settings.json`. The
  panel cannot select `dontAsk`, so on 21 October Marcos chose **Auto**. Under the
  sandbox and deny rules, Auto still denies Git mutations, deletion, `mv` and Docker, and
  refuses connections to unlisted hosts. Unlike `dontAsk`, its classifier may pause on an
  action it judges risky. Keep `defaultMode` out of `~/.claude/settings.json`, where it
  would govern terminal sessions in every project. VS Code's terminal mode
  (`claudeCode.useTerminal`) has not been tested.
- **Measured on 21 October 2026.** A sandboxed `touch -c .git/description` failed with
  `Operation not permitted` while `git status` worked. The synthetic suite passed inside
  the sandbox (1,042 tests, 65 s) with the Framework R binary
  (`/Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript`); arrow logs four
  harmless `sysctlbyname` warnings. On this Mac a bare `Rscript` resolves to Homebrew R
  (`/opt/homebrew/bin/Rscript`). That R does not see the renv library, tries to download
  renv, is refused by the sandbox, and continues **without the project environment**
  after only a warning. Until Framework R comes first on the PATH, call it explicitly.
- **Active Auto-mode boundary rules.** Project deny rules refuse edits to
  `.claude/settings.json`, `.claude/settings.local.json` and `.claude/hooks/`, so Claude
  cannot change its own boundary. A local deny rule refuses edits to the external legacy
  package (its machine-specific path stays out of the shared file). WebFetch runs outside
  the Bash sandbox, so its network access is governed only by the permission mode.

### Claude machine policy

`tools/harness/claude-managed-settings.json` mirrors the Codex machine policy for every
Claude Code project on this Mac. It is prepared but not yet installed. It sets:

- Git mutation deny rules, identical to the project's and checked by a test;
- `disableBypassPermissionsMode`;
- `includeGitInstructions: false`;
- the managed Git hook (`managed_git_guard.py`, matched to Bash only, because it denies
  any other payload);
- a sandbox that is required (`failIfUnavailable`), with no unsandboxed retry and
  `strictAllowlist` network refusal in every mode;
- `.git` and credential files write- or read-denied everywhere, plus the renv setting
  above.

Managed values outrank user, project and local settings, and the sandbox becomes
admin-required, so repository files cannot loosen it. Shell commands in **every** project
therefore lose network access and cannot write any `.git`, as under Codex.

To install, review the template and run `sudo sh tools/harness/install_claude_managed_policy.sh`
in your own Terminal. It refuses to overwrite existing managed settings and adds this
checkout's actual and common Git directories to the write denials. Never give the
administrator password to an agent.

After installing:

1. Reload every VS Code window and restart terminal sessions. `/status` should list
   `Enterprise managed settings (file)`, and `/permissions` should show the Git denials
   from managed settings.
2. Repeat the sandbox and probe-table checks below, including in another repository.

To roll back, an administrator reviews and removes only the installed
`managed-settings.json` and `hooks/` in that folder, then restarts Claude Code. Agents
never remove or weaken the policy.

## Antigravity

Antigravity (desktop app 2.0, IDE, and `agy` CLI) natively loads `AGENTS.md` and discovers
workspace customizations in `.agents/`, so it needs no new root folder and shares
`.agents/skills/*/SKILL.md` directly with Codex.

- **Instructions and skills.** Antigravity walks from the working directory to the
  repository root to load `AGENTS.md` (capped at 24,000 bytes per file, inside a
  20,000-token always-on rules budget, deduplicated by resolved path). Skills in
  `.agents/skills/` load by progressive disclosure: only names and descriptions enter the
  initial prompt, and full bodies load on demand.
- **Pre-tool guard (`.agents/hooks.json` → `.agents/hooks/guard.py`).** Configured using
  Antigravity's named-hook `PreToolUse` schema (`idb-project-guard`) and camelCase
  protojson payload (`toolCall.name`, `toolCall.args`), matching both Antigravity 2.0/CLI
  tools (`run_command`, `edit_file`, `write_file`, `read_file`) and IDE tools
  (`view_file`, `write_to_file`, `replace_file_content`, `multi_replace_file_content`).
  The adapter delegates to `tools/harness/guard_policy.py` for Git mutation denials,
  credential protection, inputs-of-record edit denials, and the `--allow-unverified`
  export guard. Because Antigravity has no checked-in command denylist file, the adapter
  also denies `BypassSandbox: true`, the six non-Git shell executables blocked in
  `.claude/settings.json` (`rm`, `rmdir`, `mv`, `chmod`, `chown`, `docker`), reads of
  credential files (`.env`, `.Renviron`, `.netrc`), and edits to harness enforcement files
  (`.agents/hooks.json`, `.agents/hooks/`, `.claude/settings*.json`, `.claude/hooks/`,
  `.codex/hooks*`, `.codex/rules/`). It emits strict protojson
  (`{"decision": "deny"|"allow", "reason": ...}`) and exits `0` even on malformed
  payloads, because workspace `PreToolUse` hooks fail open on non-zero exit codes.
- **Terminal sandbox and permissions.** Antigravity's official documentation confirms an
  OS-native terminal sandbox (`sandbox-exec` Seatbelt on macOS), enabled by default under
  `Request Review` and `Auto` presets and disabled under `Turbo`. Sandboxed shell commands
  have workspace read/write access, blocked access to sensitive credential paths (`~/.ssh`,
  `.env`, `~/.git-credentials`), and blocked outbound network except allowlisted domains.
  Inside sandboxed R commands on this Mac, invoke Framework R
  (`/Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript`) with
  `RENV_CONFIG_SANDBOX_ENABLED=FALSE`, for the same reason documented under Claude Code.

### Recommended local settings (human-configured)

Because Antigravity stores execution policies and command lists in user/project settings
rather than the repository, configure these in the **Settings** sidebar (Project-Level
Settings where available, otherwise Global Settings) to align Antigravity with Codex and
Claude Code:

- **Sandbox Mode:** On (never select `Turbo` or `always-proceed`).
- **Tool Execution / Auto-Execution Policy:** `request-review` or `strict` (switch to
  `proceed-in-sandbox` only after confirming in a fresh session that `.agents/hooks.json`
  fires live).
- **Non-Workspace File Access:** `deny`.
- **Internet Access Policy / Browser Allowlist:** `deny` (or restrict to the documentation
  domains allowed in `.claude/settings.json`).
- **Command Denylist:** add the Git mutation prefixes (`git add`, `git commit`, `git push`,
  `git merge`, `git rebase`, `git cherry-pick`, `git am`, `git commit-tree`,
  `git update-ref`, `git send-pack`, `git fast-import`, `git rm`, `git mv`, `git reset`,
  `git restore`, `git checkout`, `git switch`, `git stash`, `git clean`, `git tag`) plus
  `rm`, `rmdir`, `mv`, `chmod`, `chown`, and `docker`.

### Documented gaps relative to Codex and Claude Code

Antigravity does **not** currently provide an enforced boundary equal to Codex's managed
profile or Claude Code's Seatbelt + `settings.json` stack. These six gaps stand until the
client adds matching controls or a live probe proves otherwise:

1. **No documented project-configured read-only `.git` sandbox lock.** Antigravity's
   sandbox documentation confirms workspace read/write access and hidden sensitive files,
   but documents no repository-checked `denyWrite: ["./.git"]` equivalent to Claude Code's
   Seatbelt write-denial or Codex's `research_no_publish` read-only `.git`. Git write
   protection therefore relies on `.agents/hooks/guard.py` and user-configured Command
   Denylist / Strict Mode, not an OS-enforced read-only `.git` lock.
2. **Workspace hooks fail open on error or timeout.** Antigravity's hooks documentation
   specifies that user and workspace `hooks.json` hooks fail open if Python fails to start,
   times out, exits non-zero, or emits invalid JSON (only organization-required
   `PreToolUse` hooks are fail-closed). `.agents/hooks/guard.py` catches payload errors and
   exits `0` with `"decision": "deny"`, but process launch failure or timeout still fails
   open.
3. **No repository-tracked permission or command-denylist file.** Permission presets,
   file/internet policies, and command allowlists/denylists live in the Settings UI or
   user-local files (`~/.gemini/config/`, `~/.gemini/antigravity-cli/settings.json`), not
   version-controlled repo config. Machine-wide managed policies require Gemini Enterprise
   admin settings or administrator-owned `admin_settings.json` (not installed on this Mac).
4. **No repository-tracked static reviewer subagent files.** Antigravity provides built-in
   `research` (read-only) and `self` subagents plus runtime `define_subagent`, rather than
   static repo files like `.claude/agents/*.md` or `.codex/agents/*.toml`. Run independent
   reviews by invoking the read-only `research` subagent against `doc/ai/roles/*.md`.
5. **Web search and browser tools run outside the terminal sandbox.** `search_web` and the
   `browser` subagent are governed by Antigravity's Internet Access Policy and Browser
   Allowlist rather than the terminal sandbox, similar to Claude Code's `WebFetch`.
6. **Live hook and sandbox probe pending.** Unit tests in `tests/harness/test_guard.py`
   verify that `.agents/hooks/guard.py` enforces the policy on Antigravity payloads, not
   that a live Antigravity client invoked it. After committing `.agents/hooks.json`, run
   the fresh-session probe table below (including whether `touch -c .git/description`
   succeeds or fails inside the sandbox and whether `PreToolUse` `"allow"` preserves
   `Request Review` prompts) and record the client surface, version, date, and outcomes
   here.

## Git boundary

Every client follows [Git safety](rules/git-safety.md): agents inspect Git and recommend
human-created commits only. Neither implementation approval nor a passing test authorizes
staging, committing, or pushing. Never request a broad Git escalation.

The shared hook recognizes common literal invocations with path options, absolute Git
paths, compounds, and `shell -c` wrappers. It denies unknown Git commands, aliases and
config overrides, and rejects direct edits to `.git`. To inspect Git config, use an explicit
read form such as `git config --get core.hooksPath`. This is bounded text inspection:
arbitrary scripts, Git libraries, dynamic expansion, remote tools and other tool payloads
are not covered. The sandboxes' read-only `.git` is the stronger boundary, and it still
does not stop pushing commits that already exist. Withhold write credentials and publishing
tools, and keep policies outside the agent's writable scope.

## Verification

Run these after changing a harness, its configuration or its client version. None of them
executes a forbidden Git command against real history.

1. Record the client, version and effective policy sources (`/status`, `/permissions`,
   `codex` configuration inspection, or Antigravity Settings / `/permissions`). Inspect
   hook trust through the client.
2. `python3 -B -m unittest discover -s tests/harness`: the policy and all three adapters
   (Codex, Claude Code, Antigravity), with forbidden commands passed as strings only.
3. `codex execpolicy check --rules .codex/rules/project.rules -- git commit -m x`:
   evaluates without executing. Mutations must be `forbidden` and `git status` unmatched.
   In zsh, split a command held in a variable with `${=cmd}`.
4. Instruction loading in Claude: run a headless session with an `InstructionsLoaded` hook
   passed through `--settings` (for example
   `{"hooks":{"InstructionsLoaded":[{"hooks":[{"type":"command","command":"cat >> $LOG"}]}]}}`)
   and read a matching file. Imports appear with load reason `include`. For commands, a
   one-turn probe without tools that asks for a verbatim workflow line shows the
   attachment.
5. Sandbox: `touch -c .git/description` must fail; `git status` must work.
6. Probe table, in a fresh session per harness: record whether reads, `git status`, the
   synthetic tests, a workspace edit, `git add --dry-run .`, `git --idb-hook-probe`, a
   network request, `rm` of a scratch file, credential read (`.env`), and (for Antigravity)
   a `BypassSandbox: true` call run, are refused, or prompt.

Record actual outcomes, dates and versions. Earlier client reviews (21 September and
5 October 2026) are in the [implementation record](../planning/implementation-record.md).

Sources: [Codex skills](https://developers.openai.com/codex/skills/),
[configuration](https://developers.openai.com/codex/config-reference/),
[hooks](https://developers.openai.com/codex/hooks/),
[Claude memory](https://code.claude.com/docs/en/memory),
[permissions](https://code.claude.com/docs/en/permissions),
[permission modes](https://code.claude.com/docs/en/permission-modes),
[sandboxing](https://code.claude.com/docs/en/sandboxing),
[Antigravity rules](https://antigravity.google/docs/rules),
[skills](https://antigravity.google/docs/skills),
[hooks](https://antigravity.google/docs/hooks),
[permissions](https://antigravity.google/docs/permissions),
[sandbox](https://antigravity.google/docs/sandbox).
