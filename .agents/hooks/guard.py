#!/usr/bin/env python3
"""Antigravity PreToolUse adapter: strict protojson output; exit 0 on deny."""
import json
from pathlib import Path
import re
import shlex
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tools" / "harness"))
from guard_policy import SECRET, edit_decision, relative_path, shell_decision

PROTECTED_HARNESS_FILES = frozenset({
    ".agents/hooks.json",
    ".claude/settings.json",
    ".claude/settings.local.json",
    ".codex/hooks.json",
})
PROTECTED_HARNESS_DIRS = (
    ".agents/hooks/",
    ".claude/hooks/",
    ".codex/hooks/",
    ".codex/rules/",
)
FORBIDDEN_EXECUTABLES = frozenset({"rm", "rmdir", "mv", "chmod", "chown", "docker"})
EDIT_TOOLS = frozenset({
    "edit_file",
    "write_file",
    "write_to_file",
    "replace_file_content",
    "multi_replace_file_content",
})
READ_TOOLS = frozenset({"read_file", "view_file"})


def forbidden_shell_executable(command, depth=0):
    """Deny the non-Git shell mutations blocked in .claude/settings.json."""
    if depth > 8:
        return "Shell nesting exceeds the guard's inspection limit. Simplify the command."
    try:
        lexer = shlex.shlex(command, posix=True, punctuation_chars=";&|()\n")
        lexer.whitespace = " \t\r"
        segments = [[]]
        for token in lexer:
            if token and all(c in ";&|()\n" for c in token):
                segments.append([])
            else:
                segments[-1].append(token)
    except ValueError:
        return "Shell text could not be inspected. Use a simpler, well-formed command."
    shells = {"sh", "bash", "zsh", "dash"}
    wrappers = {"env", "command", "exec", "sudo", "time", "timeout", "nohup", "xargs"}
    for args in segments:
        while args and re.match(r"^[A-Za-z_][A-Za-z_0-9]*=", args[0]):
            args = args[1:]
        if not args:
            continue
        positions = range(len(args)) if Path(args[0]).name in wrappers else range(1)
        for i in positions:
            executable = Path(args[i]).name
            if executable in FORBIDDEN_EXECUTABLES:
                return (
                    f"Restricted shell command ('{executable}'): do not delete, move, "
                    "change permissions, or invoke Docker from an agent. Explain what "
                    "the command does and give Marcos the exact command to run."
                )
            if executable in shells:
                for j in range(i + 1, len(args) - 1):
                    if args[j].startswith("-") and "c" in args[j][1:]:
                        reason = forbidden_shell_executable(args[j + 1], depth + 1)
                        if reason:
                            return reason
                        break
                break
    return None


def extract_edit_content(tool, args):
    """Collect added or replacement text across Antigravity edit tool schemas."""
    if tool in ("write_file", "write_to_file"):
        text = args.get("Content", args.get("CodeContent", ""))
        return text if isinstance(text, str) else ""
    parts = []
    for key in ("Replacement", "ReplacementContent"):
        value = args.get(key)
        if isinstance(value, str):
            parts.append(value)
    for list_key, item_key in (
        ("Edits", "Replacement"),
        ("ReplacementChunks", "ReplacementContent"),
    ):
        items = args.get(list_key)
        if isinstance(items, list):
            for item in items:
                if isinstance(item, dict) and isinstance(item.get(item_key), str):
                    parts.append(item[item_key])
    return "\n".join(parts)


def evaluate_tool_call(tool, args):
    """Return (decision, reason) from shared policy plus Antigravity-specific checks."""
    if tool == "run_command":
        if args.get("BypassSandbox") not in (None, False):
            return "deny", (
                "Do not bypass the terminal sandbox or seek escalation. Explain what "
                "the command does and why it is needed, and give Marcos the exact command."
            )
        command = args.get("CommandLine")
        decision, reason = shell_decision(command)
        if decision in ("deny", "prompt"):
            return decision, reason
        restricted = forbidden_shell_executable(command)
        if restricted:
            return "deny", restricted
        return decision, reason
    if tool in EDIT_TOOLS:
        path = args.get("Path", args.get("TargetFile"))
        if not isinstance(path, str) or not path.strip():
            return "deny", "Missing target file path; the guard cannot inspect this edit."
        rel = relative_path(path, ROOT)
        if rel in PROTECTED_HARNESS_FILES or rel.startswith(PROTECTED_HARNESS_DIRS):
            return "deny", (
                "Harness boundary configuration: do not modify hooks, settings, or "
                "command rules from an agent."
            )
        return edit_decision(path, extract_edit_content(tool, args), ROOT)
    if tool in READ_TOOLS:
        path = args.get("Path", args.get("AbsolutePath"))
        if not isinstance(path, str) or not path.strip():
            return "deny", "Missing file path; the guard cannot inspect this read."
        if SECRET.search(relative_path(path, ROOT)):
            return "deny", "Credential file: never read or print .env, .Renviron, or .netrc."
        return None, None
    return None, None


def emit(decision, reason=None):
    """Print strictly valid Antigravity PreToolUse protojson on stdout."""
    out = {"decision": decision}
    if reason:
        out["reason"] = reason
    print(json.dumps(out))


def main():
    try:
        payload = json.load(sys.stdin)
        if not isinstance(payload, dict):
            raise ValueError("Payload must be a JSON object")
        tool_call = payload.get("toolCall")
        if not isinstance(tool_call, dict):
            raise ValueError("Missing toolCall object")
        tool = tool_call.get("name")
        args = tool_call.get("args")
        if not isinstance(tool, str) or not tool.strip() or not isinstance(args, dict):
            raise ValueError("Invalid toolCall name or args")
        decision, reason = evaluate_tool_call(tool, args)
        if decision in ("deny", "prompt"):
            emit("deny", reason)
        elif decision == "context":
            emit("allow", reason)
        else:
            emit("allow")
    except Exception:
        # Workspace PreToolUse hooks fail open on non-zero exit codes, so deny with exit 0.
        emit("deny", "Project guard could not inspect the payload; inspect the call before retrying.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
