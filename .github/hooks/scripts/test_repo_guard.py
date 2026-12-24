#!/usr/bin/env python3
"""Unit tests for .github/hooks/scripts/repo_guard.py and repo-guardrails.json."""
from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
HOOK_CONFIG = SCRIPT_DIR.parent / "repo-guardrails.json"
SCRIPT_PATH = SCRIPT_DIR / "repo_guard.py"

sys.path.insert(0, str(SCRIPT_DIR))
import repo_guard  # noqa: E402


class TestHookConfig(unittest.TestCase):
    def test_config_schema_version_and_events(self) -> None:
        config = json.loads(HOOK_CONFIG.read_text(encoding="utf-8"))
        self.assertEqual(config["version"], 1)
        self.assertIn("preToolUse", config["hooks"])
        self.assertIn("postToolUse", config["hooks"])
        for event in ("preToolUse", "postToolUse"):
            entries = config["hooks"][event]
            self.assertIsInstance(entries, list)
            self.assertGreaterEqual(len(entries), 1)
            entry = entries[0]
            self.assertEqual(entry["type"], "command")
            self.assertIn("repo_guard.py", entry["bash"])
            self.assertIn("repo_guard.py", entry["powershell"])
            self.assertIn(event, entry["bash"])
            self.assertIn(event, entry["powershell"])


class TestGitPushGuard(unittest.TestCase):
    def _make_git_dir(self, root: Path, branch: str) -> Path:
        git_dir = root / ".git"
        git_dir.mkdir(parents=True, exist_ok=True)
        (git_dir / "HEAD").write_text(f"ref: refs/heads/{branch}\n", encoding="utf-8")
        return root

    def _make_worktree(self, root: Path, branch: str) -> Path:
        actual_git = root / "git-common" / "worktrees" / "wt1"
        actual_git.mkdir(parents=True, exist_ok=True)
        (actual_git / "HEAD").write_text(f"ref: refs/heads/{branch}\n", encoding="utf-8")
        wt = root / "wt1"
        wt.mkdir(parents=True, exist_ok=True)
        (wt / ".git").write_text(f"gitdir: {actual_git}\n", encoding="utf-8")
        return wt

    def test_blocks_explicit_pushes_to_main_and_master(self) -> None:
        blocked = [
            "git push origin main",
            "git push -u origin main",
            "git push --force origin HEAD:main",
            "git push origin +HEAD:refs/heads/main",
            "git push origin refs/heads/main",
            "git push origin master",
            "git push origin :main",
            "git push --delete origin main",
            "git --no-pager push origin main",
            "git -C . push origin main",
            "git status && git push origin main",
            "echo ok & git push origin main",
            "& git push origin main",
            '& "C:\\Program Files\\Git\\bin\\git.exe" push origin main',
            "echo ok; & git push origin main",
            "git push origin main 2>&1",
            "git push origin main&",
            "git push --mirror origin",
            "git push --all origin",
        ]
        for cmd in blocked:
            with self.subTest(cmd=cmd):
                res = repo_guard.handle_pre_tool_use({
                    "toolName": "bash",
                    "toolArgs": {"command": cmd},
                })
                self.assertEqual(res.get("permissionDecision"), "deny")
                self.assertIn("main", res.get("permissionDecisionReason", ""))

    def test_allows_feature_branch_pushes_and_non_push_mentions(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = self._make_git_dir(Path(tmp), "feat/new-guardrails")
            allowed = [
                "git push origin feat/new-guardrails",
                "git push origin feat/new-guardrails 2>&1",
                "git push -u origin HEAD",
                "git push origin @",
                "git push origin feat:@",
                "git push",
                "git push origin",
                'echo "git push origin main"',
                'echo "ok & git push origin main"',
                'git commit -m "block git push origin main"',
                "git status",
            ]
            for cmd in allowed:
                with self.subTest(cmd=cmd):
                    res = repo_guard.handle_pre_tool_use({
                        "toolName": "powershell",
                        "cwd": str(repo),
                        "toolArgs": {"command": cmd},
                    })
                    self.assertEqual(res, {})

    def test_blocks_bare_and_head_push_when_checked_out_on_main(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = self._make_git_dir(Path(tmp), "main")
            for cmd in (
                "git push",
                "git push origin",
                "git push -u origin HEAD",
                "git push origin @",
                "git push origin +@",
                "git push origin feat:@",
                "git push origin feat:HEAD",
            ):
                with self.subTest(cmd=cmd):
                    res = repo_guard.handle_pre_tool_use({
                        "toolName": "bash",
                        "cwd": str(repo),
                        "toolArgs": {"command": cmd},
                    })
                    self.assertEqual(res.get("permissionDecision"), "deny")

    def test_blocks_bare_push_in_git_worktree_on_main(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            wt = self._make_worktree(Path(tmp), "main")
            res = repo_guard.handle_pre_tool_use({
                "toolName": "powershell",
                "cwd": str(wt),
                "toolArgs": {"command": "git push origin"},
            })
            self.assertEqual(res.get("permissionDecision"), "deny")

    def test_split_shell_segments_handles_ampersand_and_redirections(self) -> None:
        self.assertEqual(
            repo_guard.split_shell_segments("echo ok & git push origin main"),
            ["echo ok", "git push origin main"],
        )
        self.assertEqual(
            repo_guard.split_shell_segments("echo ok && & git push origin main"),
            ["echo ok", "git push origin main"],
        )
        self.assertEqual(
            repo_guard.split_shell_segments('& "git" push origin main 2>&1'),
            ['"git" push origin main 2>&1'],
        )

    def test_allows_explicit_feature_push_even_if_cwd_is_main(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = self._make_git_dir(Path(tmp), "main")
            res = repo_guard.handle_pre_tool_use({
                "toolName": "bash",
                "cwd": str(repo),
                "toolArgs": {"command": "git push origin feat/safe-branch"},
            })
            self.assertEqual(res, {})


class TestDescriptionDependencyGuard(unittest.TestCase):
    def test_asks_before_editing_description_dependencies(self) -> None:
        cases = [
            {
                "toolName": "edit",
                "cwd": r"C:\repo\finnts",
                "toolArgs": {
                    "path": r"C:\repo\finnts\DESCRIPTION",
                    "old_str": "    yardstick",
                    "new_str": "    yardstick,\n    newpkg",
                },
            },
            {
                "toolName": "edit",
                "toolArgs": json.dumps({
                    "path": "DESCRIPTION",
                    "old_str": "Suggests:\n    vip (>= 0.5.0)",
                    "new_str": "Suggests:\n    vip (>= 0.5.0),\n    extra",
                }),
            },
            {
                "toolName": "create",
                "toolArgs": {"path": "DESCRIPTION", "file_text": "Package: finnts\n"},
            },
            {
                "toolName": "apply_patch",
                "toolArgs": {
                    "patch": (
                        "*** Begin Patch\n"
                        "*** Update File: DESCRIPTION\n"
                        "@@\n"
                        "-    yardstick\n"
                        "+    yardstick,\n"
                        "+    newpkg\n"
                        "*** End Patch\n"
                    )
                },
            },
            {
                "toolName": "apply_patch",
                "toolArgs": {
                    "patch": (
                        "*** Begin Patch\n"
                        "*** Add File: DESCRIPTION\n"
                        "+Version: 0.7.0.9028\n"
                        "*** End Patch\n"
                    )
                },
            },
            {
                "toolName": "apply_patch",
                "cwd": r"C:\repo\finnts",
                "toolArgs": {
                    "patch": (
                        "--- a/C:\\repo\\finnts\\DESCRIPTION\n"
                        "+++ b/C:\\repo\\finnts\\DESCRIPTION\n"
                        "@@\n"
                        "-    yardstick\n"
                        "+    yardstick,\n"
                        "+    newpkg\n"
                    )
                },
            },
            {
                "toolName": "powershell",
                "toolArgs": {"command": 'Set-Content DESCRIPTION "Package: finnts"'},
            },
            {
                "toolName": "bash",
                "toolArgs": {"command": "R -q -e 'usethis::use_package(\"foo\")'"},
            },
        ]
        for payload in cases:
            with self.subTest(payload=payload):
                res = repo_guard.handle_pre_tool_use(payload)
                self.assertEqual(res.get("permissionDecision"), "ask")
                self.assertIn("DESCRIPTION", res.get("permissionDecisionReason", ""))

    def test_allows_pure_version_bump_and_reads_of_description(self) -> None:
        allowed = [
            {
                "toolName": "edit",
                "toolArgs": {
                    "path": "DESCRIPTION",
                    "old_str": "Version: 0.7.0.9027",
                    "new_str": "Version: 0.7.0.9028",
                },
            },
            {
                "toolName": "apply_patch",
                "toolArgs": {
                    "patch": (
                        "*** Begin Patch\n"
                        "*** Update File: DESCRIPTION\n"
                        "@@\n"
                        "-Version: 0.7.0.9027\n"
                        "+Version: 0.7.0.9028\n"
                        "*** End Patch\n"
                    )
                },
            },
            {
                "toolName": "bash",
                "toolArgs": {"command": "cat DESCRIPTION"},
            },
            {
                "toolName": "view",
                "toolArgs": {"path": "DESCRIPTION"},
            },
            {
                "toolName": "edit",
                "cwd": r"C:\repo\finnts",
                "toolArgs": {
                    "path": r"C:\repo\finnts\tests\testthat\fixtures\DESCRIPTION",
                    "old_str": "Imports: a",
                    "new_str": "Imports: a, b",
                },
            },
        ]
        for payload in allowed:
            with self.subTest(payload=payload):
                self.assertEqual(repo_guard.handle_pre_tool_use(payload), {})


class TestPostToolUseReminders(unittest.TestCase):
    def test_reminds_after_editing_claude_files(self) -> None:
        res = repo_guard.handle_post_tool_use({
            "toolName": "edit",
            "cwd": r"C:\repo\finnts",
            "toolArgs": {"path": r"C:\repo\finnts\.claude\rules\r-package.md"},
        })
        ctx = res.get("additionalContext", "")
        self.assertIn("generate-agent-adapters.R", ctx)
        self.assertNotIn("devtools::document", ctx)

    def test_reminds_after_editing_r_source_files(self) -> None:
        res = repo_guard.handle_post_tool_use({
            "tool_name": "Edit",
            "cwd": "/workspace/finnts",
            "tool_input": {"file_path": "/workspace/finnts/R/prep_data.R"},
        })
        ctx = res.get("additionalContext", "")
        self.assertIn("devtools::document()", ctx)
        self.assertIn("devtools::test(filter", ctx)
        self.assertNotIn("generate-agent-adapters.R", ctx)

    def test_combines_reminders_for_multi_file_patch(self) -> None:
        res = repo_guard.handle_post_tool_use({
            "toolName": "apply_patch",
            "toolArgs": {
                "patch": (
                    "*** Begin Patch\n"
                    "*** Update File: .claude/skills/verify/SKILL.md\n"
                    "*** Update File: R/utility.R\n"
                    "*** End Patch\n"
                )
            },
        })
        ctx = res.get("additionalContext", "")
        self.assertIn("generate-agent-adapters.R", ctx)
        self.assertIn("devtools::document()", ctx)

    def test_no_reminder_for_unrelated_or_readonly_tools(self) -> None:
        cases = [
            {"toolName": "edit", "toolArgs": {"path": "README.md"}},
            {"toolName": "edit", "toolArgs": {"path": "skills/finn/scripts/run.R"}},
            {"toolName": "edit", "toolArgs": {"path": "tests/testthat/test-prep_data.R"}},
            {"toolName": "view", "toolArgs": {"path": "R/prep_data.R"}},
        ]
        for payload in cases:
            with self.subTest(payload=payload):
                self.assertEqual(repo_guard.handle_post_tool_use(payload), {})


class TestCliInvocation(unittest.TestCase):
    def test_cli_roundtrip_and_malformed_json_is_safe(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPT_PATH), "preToolUse"],
            input=json.dumps({
                "toolName": "bash",
                "toolArgs": {"command": "git push origin main"},
            }),
            text=True,
            capture_output=True,
            check=False,
        )
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(json.loads(proc.stdout)["permissionDecision"], "deny")

        bad = subprocess.run(
            [sys.executable, str(SCRIPT_PATH), "preToolUse"],
            input="{not valid json",
            text=True,
            capture_output=True,
            check=False,
        )
        self.assertEqual(bad.returncode, 0)
        self.assertEqual(json.loads(bad.stdout), {})


if __name__ == "__main__":
    unittest.main()
