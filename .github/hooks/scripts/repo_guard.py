#!/usr/bin/env python3
"""Repository-level Copilot guardrails for microsoft/finnts.

Implements preToolUse and postToolUse hooks configured in
.github/hooks/repo-guardrails.json using Python 3 standard library only:
  - preToolUse:
      1. Block direct `git push` to `main` (or `master`).
      2. Require confirmation (`ask`) before editing DESCRIPTION dependencies.
  - postToolUse:
      3. Remind to run `Rscript tools/generate-agent-adapters.R` after editing `.claude/`.
      4. Remind to run `devtools::document()` and targeted parallel
         `devtools::test(filter = ...)` after editing `R/`.
"""
from __future__ import annotations

import json
import os
import re
import sys
from pathlib import Path
from typing import Any

PROTECTED_BRANCHES = frozenset({"main", "master"})
HEAD_ALIASES = frozenset({"HEAD", "@"})

SHELL_TOOLS = frozenset({
    "bash",
    "powershell",
    "shell",
    "run_in_terminal",
    "terminal",
    "execute_command",
    "run_command",
    "cmd",
    "sh",
})

EDIT_TOOLS = frozenset({
    "edit",
    "create",
    "write",
    "write_file",
    "edit_file",
    "create_file",
    "str_replace_editor",
    "str_replace",
    "apply_patch",
    "patch",
    "replace_string_in_file",
    "multi_replace_string_in_file",
    "insert_edit_into_file",
})

GIT_GLOBAL_VALUE_OPTS = frozenset({
    "-C",
    "-c",
    "--git-dir",
    "--work-tree",
    "--namespace",
    "--config-env",
    "--super-prefix",
})

GIT_PUSH_VALUE_OPTS = frozenset({
    "-o",
    "--push-option",
    "--repo",
    "--receive-pack",
    "--exec",
})

SAFE_DESCRIPTION_FIELD_RE = re.compile(r"^(?:Version|Date|RoxygenNote)\s*:")

SHELL_DESCRIPTION_MUTATION_PATTERNS = (
    re.compile(
        r"(?<![0-9A-Za-z_])>{1,2}\s*[\"']?(?:\.[/\\])?DESCRIPTION[\"']?(?:\s|$|;|&&|\|\|)"
    ),
    re.compile(r"\bsed\b[^\n;|&]*\s-i(?:\S*)?[^\n;|&]*\bDESCRIPTION\b"),
    re.compile(
        r"\b(?:Set-Content|Add-Content|Out-File|tee)\b[^\n;|&]*\bDESCRIPTION\b",
        re.IGNORECASE,
    ),
    re.compile(
        r"\b(?:usethis::use_package|usethis::use_dev_package|desc::desc_set_dep|desc::desc_del_dep)\b"
    ),
)

PATCH_FILE_HEADER_RE = re.compile(
    r"^(?:\*\*\*\s+(?:Update|Add|Delete)\s+File:\s*(.+?)\s*$|\+\+\+\s+(?:b/)?(.+?)\s*$)",
    re.MULTILINE,
)

PUSH_MAIN_REASON = (
    "Direct `git push` to `main` is blocked by repository guardrails. "
    "Push a feature branch and open a pull request instead."
)

DESCRIPTION_ASK_REASON = (
    "Editing `DESCRIPTION` may change package dependencies "
    "(Depends/Imports/LinkingTo/Suggests). Never add, remove, or move a finnts "
    "dependency without explicit maintainer approval "
    "(see `.claude/rules/r-package.md` and `.claude/rules/optional-dependencies.md`)."
)

CLAUDE_REMINDER = (
    "Reminder: You edited canonical guidance under `.claude/`. Run "
    "`Rscript tools/generate-agent-adapters.R` (or "
    "`./tools/run-r.ps1 -File tools/generate-agent-adapters.R` on Windows) and "
    "`Rscript tools/validate-agent-guidance.R` so generated GitHub, Cursor, and "
    "Codex adapters stay in sync for CI."
)

R_SOURCE_REMINDER = (
    "Reminder: You edited R source under `R/`. Run `devtools::document()` if "
    "roxygen or exports changed (and verify function docs per `.claude/rules/r-package.md`), "
    "then run targeted parallel tests with `TESTTHAT_PARALLEL=true` and "
    "`TESTTHAT_CPUS=8` via `devtools::test(filter = \"<pattern>\")` (or use `/verify`)."
)


def parse_tool_args(raw: Any) -> dict[str, Any]:
    """Normalize toolArgs/tool_input into a dictionary."""
    if isinstance(raw, dict):
        return raw
    if isinstance(raw, str):
        text = raw.strip()
        if not text:
            return {}
        try:
            parsed = json.loads(text)
        except json.JSONDecodeError:
            return {"raw": text}
        return parsed if isinstance(parsed, dict) else {"raw": text}
    return {}


def normalize_repo_path(raw_path: str, cwd: str | None = None) -> str:
    """Return a clean POSIX-style path relative to cwd when possible."""
    text = raw_path.strip().strip("\"'")
    if not text:
        return ""
    text = text.replace("\\", "/")

    if cwd:
        cwd_posix = cwd.strip().replace("\\", "/").rstrip("/")
        if cwd_posix:
            if text.lower() == cwd_posix.lower():
                return ""
            prefix = cwd_posix + "/"
            if text.lower().startswith(prefix.lower()):
                text = text[len(prefix):]

    while text.startswith("./"):
        text = text[2:]
    return text


def extract_paths(tool_name: str, args: dict[str, Any], cwd: str | None = None) -> list[str]:
    """Extract normalized target file paths from an edit/create/patch tool payload."""
    found: list[str] = []

    def add(candidate: Any) -> None:
        if isinstance(candidate, str) and candidate.strip():
            norm = normalize_repo_path(candidate, cwd)
            if norm and norm not in found:
                found.append(norm)

    for key in ("path", "file_path", "filePath", "target_file", "targetFile", "filename", "file"):
        add(args.get(key))

    for key in ("paths", "files", "edits"):
        value = args.get(key)
        if isinstance(value, list):
            for item in value:
                if isinstance(item, str):
                    add(item)
                elif isinstance(item, dict):
                    for subkey in ("path", "file_path", "filePath", "target_file", "file"):
                        add(item.get(subkey))

    if tool_name in {"apply_patch", "patch"}:
        for key in ("patch", "input", "diff", "content", "raw"):
            text = args.get(key)
            if isinstance(text, str):
                for match in PATCH_FILE_HEADER_RE.finditer(text):
                    candidate = match.group(1) or match.group(2)
                    if candidate and candidate != "/dev/null":
                        add(candidate)

    return found


def is_repo_description(path: str) -> bool:
    """Return True if path refers to the package root DESCRIPTION file."""
    clean = path.strip("/")
    if not clean:
        return False
    if clean == "DESCRIPTION":
        return True
    parts = [p for p in clean.split("/") if p]
    if not parts or parts[-1] != "DESCRIPTION":
        return False
    # Absolute path outside cwd: avoid false positives on test fixtures.
    if path.startswith("/") or (len(parts[0]) == 2 and parts[0][1] == ":"):
        lower_parents = {p.lower() for p in parts[:-1]}
        return not bool(lower_parents & {"tests", "testthat", "fixtures", "inst"})
    return False


def is_claude_path(path: str) -> bool:
    """Return True if path is under the canonical .claude/ directory."""
    parts = [p for p in path.split("/") if p]
    if not parts:
        return False
    if parts[0] == ".claude":
        return True
    if path.startswith("/") or (len(parts[0]) == 2 and parts[0][1] == ":"):
        return ".claude" in parts[:-1]
    return False


def is_r_source_path(path: str) -> bool:
    """Return True if path is an R source file under package R/."""
    parts = [p for p in path.split("/") if p]
    if len(parts) < 2:
        return False
    if not parts[-1].lower().endswith(".r"):
        return False
    if parts[0] == "R":
        return True
    if path.startswith("/") or (len(parts[0]) == 2 and parts[0][1] == ":"):
        lower_parents = {p.lower() for p in parts[:-2]}
        if lower_parents & {"tests", "skills", "vignettes", "tools"}:
            return False
        return parts[-2] == "R"
    return False


def is_safe_description_metadata_edit(
    tool_name: str, args: dict[str, Any], cwd: str | None = None
) -> bool:
    """Return True only when a DESCRIPTION edit strictly modifies safe metadata fields."""
    if tool_name in {"create", "write", "write_file", "create_file"}:
        return False

    if tool_name in {"apply_patch", "patch"}:
        patch_text = None
        for key in ("patch", "input", "diff", "content", "raw"):
            if isinstance(args.get(key), str):
                patch_text = args[key]
                break
        if not patch_text:
            return False
        in_description = False
        changed_lines: list[str] = []
        for line in patch_text.splitlines():
            if line.startswith(("*** Update File:", "*** Add File:", "*** Delete File:")):
                target = line.split(":", 1)[1].strip()
                is_desc = is_repo_description(normalize_repo_path(target, cwd))
                if is_desc and line.startswith(("*** Add File:", "*** Delete File:")):
                    return False
                in_description = is_desc
                continue
            if line.startswith("+++ "):
                target = re.sub(r"^b/", "", line[4:].strip())
                in_description = is_repo_description(normalize_repo_path(target, cwd))
                continue
            if line.startswith("--- "):
                continue
            if in_description and line.startswith(("+", "-")):
                changed_lines.append(line[1:])
        return bool(changed_lines) and all(
            SAFE_DESCRIPTION_FIELD_RE.match(ln) for ln in changed_lines
        )

    old_text = None
    new_text = None
    for old_key, new_key in (
        ("old_str", "new_str"),
        ("old_string", "new_string"),
        ("oldString", "newString"),
    ):
        if isinstance(args.get(old_key), str) and isinstance(args.get(new_key), str):
            old_text = args[old_key]
            new_text = args[new_key]
            break

    if old_text is None or new_text is None:
        return False

    old_lines = old_text.splitlines()
    new_lines = new_text.splitlines()
    # Keep only lines that actually changed (trim shared prefix and suffix).
    prefix = 0
    while prefix < len(old_lines) and prefix < len(new_lines) and old_lines[prefix] == new_lines[prefix]:
        prefix += 1
    suffix = 0
    while (
        suffix < (len(old_lines) - prefix)
        and suffix < (len(new_lines) - prefix)
        and old_lines[len(old_lines) - 1 - suffix] == new_lines[len(new_lines) - 1 - suffix]
    ):
        suffix += 1

    changed = (
        old_lines[prefix : len(old_lines) - suffix]
        + new_lines[prefix : len(new_lines) - suffix]
    )
    if not changed:
        return True
    return all(SAFE_DESCRIPTION_FIELD_RE.match(ln) for ln in changed)


def split_shell_segments(command: str) -> list[str]:
    """Split a shell command string on unquoted control operators."""
    segments: list[str] = []
    buf: list[str] = []
    in_single = False
    in_double = False
    i = 0
    n = len(command)

    while i < n:
        ch = command[i]
        if ch == "'" and not in_double:
            in_single = not in_single
            buf.append(ch)
            i += 1
            continue
        if ch == '"' and not in_single:
            in_double = not in_double
            buf.append(ch)
            i += 1
            continue
        if ch == "\\" and in_double and i + 1 < n and command[i + 1] in {'"', "\\"}:
            buf.append(command[i : i + 2])
            i += 2
            continue

        if not in_single and not in_double:
            if ch in {"\n", ";"}:
                seg = "".join(buf).strip()
                if seg:
                    segments.append(seg)
                buf = []
                i += 1
                continue
            if command[i : i + 2] in {"&&", "||"}:
                seg = "".join(buf).strip()
                if seg:
                    segments.append(seg)
                buf = []
                i += 2
                continue
            if ch == "|":
                seg = "".join(buf).strip()
                if seg:
                    segments.append(seg)
                buf = []
                i += 1
                continue
            if ch == "&":
                # Keep shell redirections (e.g. 2>&1, >&2, <&, &>file) intact;
                # split on Bash background/separator `&` and drop leading PowerShell `&`.
                prev_ch = command[i - 1] if i > 0 else ""
                next_ch = command[i + 1] if i + 1 < n else ""
                if prev_ch in {">", "<"} or next_ch == ">":
                    buf.append(ch)
                    i += 1
                    continue
                seg = "".join(buf).strip()
                if seg:
                    segments.append(seg)
                buf = []
                i += 1
                continue

        buf.append(ch)
        i += 1

    tail = "".join(buf).strip()
    if tail:
        segments.append(tail)
    return segments


def tokenize_segment(segment: str) -> list[str]:
    """Quote-aware tokenizer that preserves Windows backslashes."""
    tokens: list[str] = []
    buf: list[str] = []
    in_single = False
    in_double = False
    i = 0
    n = len(segment)

    while i < n:
        ch = segment[i]
        if ch == "'" and not in_double:
            in_single = not in_single
            i += 1
            continue
        if ch == '"' and not in_single:
            in_double = not in_double
            i += 1
            continue
        if ch == "\\" and in_double and i + 1 < n and segment[i + 1] in {'"', "\\"}:
            buf.append(segment[i + 1])
            i += 2
            continue
        if ch.isspace() and not in_single and not in_double:
            if buf:
                tokens.append("".join(buf))
                buf = []
            i += 1
            continue
        buf.append(ch)
        i += 1

    if buf:
        tokens.append("".join(buf))
    return tokens


def current_git_branch(start_dir: str | None) -> str | None:
    """Read the checked-out Git branch name from .git/HEAD (supports worktrees)."""
    if not start_dir:
        return None
    try:
        current = Path(start_dir).resolve()
    except OSError:
        return None

    for candidate in (current, *current.parents):
        dot_git = candidate / ".git"
        if not dot_git.exists():
            continue
        git_dir: Path | None = None
        if dot_git.is_dir():
            git_dir = dot_git
        elif dot_git.is_file():
            try:
                first_line = dot_git.read_text(encoding="utf-8", errors="replace").splitlines()[0]
            except (OSError, IndexError):
                return None
            if first_line.lower().startswith("gitdir:"):
                raw_dir = first_line.split(":", 1)[1].strip()
                resolved = Path(raw_dir)
                git_dir = resolved if resolved.is_absolute() else (candidate / resolved).resolve()
        if git_dir is None:
            return None
        head_file = git_dir / "HEAD"
        if not head_file.is_file():
            return None
        try:
            head_text = head_file.read_text(encoding="utf-8", errors="replace").strip()
        except OSError:
            return None
        prefix = "ref: refs/heads/"
        if head_text.startswith(prefix):
            return head_text[len(prefix):]
        return None
    return None


def _is_protected_ref(ref: str) -> bool:
    clean = ref.strip().lstrip("+")
    if clean.startswith("refs/heads/"):
        clean = clean[len("refs/heads/"):]
    return clean in PROTECTED_BRANCHES


def segment_pushes_protected_branch(segment: str, cwd: str | None) -> bool:
    """Return True if a single shell segment runs `git push` targeting main/master."""
    tokens = tokenize_segment(segment)
    idx = 0

    while idx < len(tokens):
        tok = tokens[idx]
        if tok in {"&", "env", "command", "sudo"}:
            idx += 1
            continue
        if re.match(r"^[A-Za-z_][A-Za-z0-9_]*=.*", tok):
            idx += 1
            continue
        break

    if idx >= len(tokens):
        return False

    exe = os.path.basename(tokens[idx].replace("\\", "/")).lower()
    if exe not in {"git", "git.exe"}:
        return False
    idx += 1

    repo_dir = cwd
    while idx < len(tokens):
        tok = tokens[idx]
        if tok == "--":
            idx += 1
            break
        if tok in GIT_GLOBAL_VALUE_OPTS:
            if tok == "-C" and idx + 1 < len(tokens):
                next_dir = tokens[idx + 1]
                if os.path.isabs(next_dir) or not repo_dir:
                    repo_dir = next_dir
                else:
                    repo_dir = os.path.join(repo_dir, next_dir)
            idx += 2
            continue
        if tok.startswith("-"):
            if tok.startswith("-C") and len(tok) > 2:
                next_dir = tok[2:]
                repo_dir = next_dir if os.path.isabs(next_dir) or not repo_dir else os.path.join(repo_dir, next_dir)
            idx += 1
            continue
        break

    if idx >= len(tokens) or tokens[idx] != "push":
        return False
    idx += 1

    positional: list[str] = []
    has_repo_flag = False
    has_mirror = False
    has_all = False
    has_delete = False

    while idx < len(tokens):
        tok = tokens[idx]
        if tok == "--":
            positional.extend(tokens[idx + 1 :])
            break
        if tok in GIT_PUSH_VALUE_OPTS:
            if tok == "--repo":
                has_repo_flag = True
            idx += 2
            continue
        if tok.startswith("--repo="):
            has_repo_flag = True
            idx += 1
            continue
        if tok == "--mirror":
            has_mirror = True
            idx += 1
            continue
        if tok == "--all":
            has_all = True
            idx += 1
            continue
        if tok in {"-d", "--delete"}:
            has_delete = True
            idx += 1
            continue
        if tok.startswith("-"):
            idx += 1
            continue
        positional.append(tok)
        idx += 1

    if has_mirror:
        return True

    refspecs = positional if has_repo_flag else positional[1:]

    if refspecs:
        branch: str | None = None
        branch_loaded = False
        for raw_spec in refspecs:
            spec = raw_spec.lstrip("+")
            if ":" in spec:
                src, dst = spec.split(":", 1)
                if _is_protected_ref(dst):
                    return True
                if dst == "" and _is_protected_ref(src):
                    return True
                if dst in HEAD_ALIASES:
                    if not branch_loaded:
                        branch = current_git_branch(repo_dir)
                        branch_loaded = True
                    if branch in PROTECTED_BRANCHES:
                        return True
            else:
                if _is_protected_ref(spec):
                    return True
                if spec in HEAD_ALIASES and not has_delete:
                    if not branch_loaded:
                        branch = current_git_branch(repo_dir)
                        branch_loaded = True
                    if branch in PROTECTED_BRANCHES:
                        return True
        return False

    # Bare `git push`, `git push origin`, or `git push --all` without explicit refspecs.
    branch = current_git_branch(repo_dir)
    if branch in PROTECTED_BRANCHES:
        return True
    if has_all:
        # `--all` pushes every local branch, including local main/master if present.
        return True
    return False


def shell_mutates_description(command: str) -> bool:
    """Return True if a shell command writes to DESCRIPTION or mutates deps."""
    return any(pattern.search(command) for pattern in SHELL_DESCRIPTION_MUTATION_PATTERNS)


def extract_shell_command(args: dict[str, Any]) -> str:
    """Extract command text from shell tool arguments."""
    for key in ("command", "cmd", "script", "input", "raw"):
        value = args.get(key)
        if isinstance(value, str) and value.strip():
            return value
    return ""


def handle_pre_tool_use(payload: dict[str, Any]) -> dict[str, Any]:
    """Evaluate preToolUse guardrails and return a Copilot hook decision object."""
    tool_name = str(payload.get("toolName") or payload.get("tool_name") or "").strip().lower()
    cwd = payload.get("cwd") if isinstance(payload.get("cwd"), str) else None
    args = parse_tool_args(payload.get("toolArgs") if "toolArgs" in payload else payload.get("tool_input"))

    if tool_name in SHELL_TOOLS:
        command = extract_shell_command(args)
        if not command:
            return {}
        for segment in split_shell_segments(command):
            if segment_pushes_protected_branch(segment, cwd):
                return {
                    "permissionDecision": "deny",
                    "permissionDecisionReason": PUSH_MAIN_REASON,
                }
        if shell_mutates_description(command):
            return {
                "permissionDecision": "ask",
                "permissionDecisionReason": DESCRIPTION_ASK_REASON,
            }
        return {}

    if tool_name in EDIT_TOOLS:
        paths = extract_paths(tool_name, args, cwd)
        if any(is_repo_description(path) for path in paths):
            if not is_safe_description_metadata_edit(tool_name, args, cwd):
                return {
                    "permissionDecision": "ask",
                    "permissionDecisionReason": DESCRIPTION_ASK_REASON,
                }
        return {}

    return {}


def handle_post_tool_use(payload: dict[str, Any]) -> dict[str, Any]:
    """Evaluate postToolUse reminders and return optional additionalContext."""
    tool_name = str(payload.get("toolName") or payload.get("tool_name") or "").strip().lower()
    if tool_name not in EDIT_TOOLS:
        return {}

    cwd = payload.get("cwd") if isinstance(payload.get("cwd"), str) else None
    args = parse_tool_args(payload.get("toolArgs") if "toolArgs" in payload else payload.get("tool_input"))
    paths = extract_paths(tool_name, args, cwd)
    if not paths:
        return {}

    reminders: list[str] = []
    if any(is_claude_path(path) for path in paths):
        reminders.append(CLAUDE_REMINDER)
    if any(is_r_source_path(path) for path in paths):
        reminders.append(R_SOURCE_REMINDER)

    if not reminders:
        return {}
    return {"additionalContext": "\n\n".join(reminders)}


def main(argv: list[str] | None = None) -> int:
    args = argv if argv is not None else sys.argv[1:]
    event = args[0] if args else ""

    try:
        raw_stdin = sys.stdin.read()
        payload = json.loads(raw_stdin) if raw_stdin.strip() else {}
        if not isinstance(payload, dict):
            payload = {}
    except Exception:
        sys.stdout.write("{}\n")
        return 0

    if not event:
        event = str(payload.get("hook_event_name") or payload.get("event") or "")

    event_key = event.strip().lower()
    try:
        if event_key == "pretooluse":
            result = handle_pre_tool_use(payload)
        elif event_key == "posttooluse":
            result = handle_post_tool_use(payload)
        else:
            result = {}
    except Exception:
        result = {}

    sys.stdout.write(json.dumps(result) + "\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
