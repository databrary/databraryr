import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import redact_findings


class SecretReportTests(unittest.TestCase):
    def test_only_locations_are_retained(self):
        marker = "do-not-export-this-marker"
        findings = [
            {
                "RuleID": "fixture",
                "File": "fixture.txt",
                "StartLine": 1,
                "EndLine": 1,
                "Commit": "a" * 40,
                "Fingerprint": "fixture-location",
                "Secret": marker,
                "Match": marker,
                "Message": marker,
            }
        ]
        result = redact_findings.redact(findings)
        self.assertNotIn(marker, json.dumps(result))
        self.assertEqual(result[0]["File"], "fixture.txt")
        self.assertNotIn("Secret", result[0])

    def test_malformed_reports_are_not_accepted(self):
        samples: tuple[object, ...] = (None, {}, ["invalid"])
        for findings in samples:
            with self.subTest(findings=findings):
                with self.assertRaises(ValueError):
                    redact_findings.redact(findings)

    def test_ci_output_contains_escaped_locations_and_no_secret_values(self):
        marker = "do-not-export-this-marker"
        filename = "fixture.txt\n::error::untrusted-filename"
        with tempfile.TemporaryDirectory() as temporary:
            source = Path(temporary) / "raw.json"
            report = Path(temporary) / "sanitized.json"
            source.write_text(
                json.dumps(
                    [
                        {
                            "RuleID": "fixture",
                            "File": filename,
                            "StartLine": 7,
                            "Commit": "a" * 40,
                            "Secret": marker,
                            "Match": marker,
                            "Message": marker,
                        }
                    ]
                )
            )
            result = subprocess.run(
                [
                    sys.executable,
                    redact_findings.__file__,
                    str(source),
                    str(report),
                    "--log-locations",
                ],
                capture_output=True,
                text=True,
                timeout=5,
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertNotIn(marker, result.stdout + result.stderr + report.read_text())
            lines = result.stdout.splitlines()
            self.assertEqual(len(lines), 1)
            self.assertTrue(lines[0].startswith("Finding: "))
            self.assertEqual(json.loads(lines[0][9:])["File"], filename)


class SecretRangeTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.repository = self.root / "repository with spaces"
        self.repository.mkdir()
        self.toolkit = self.root / "toolkit"
        self.toolkit.mkdir()
        self.arguments = self.root / "arguments.json"
        self.environment = {
            **os.environ,
            "GIT_CONFIG_NOSYSTEM": "1",
            "GIT_CONFIG_GLOBAL": os.devnull,
            "GIT_AUTHOR_NAME": "Security fixture",
            "GIT_AUTHOR_EMAIL": "fixture@example.invalid",
            "GIT_COMMITTER_NAME": "Security fixture",
            "GIT_COMMITTER_EMAIL": "fixture@example.invalid",
            "RUNNER_TEMP": str(self.root),
            "MOCK_SCANNER_ARGUMENTS": str(self.arguments),
            "MOCK_SCANNER_EXIT": "0",
            "SCAN_FULL_HISTORY": "false",
        }
        self.git("init", "-q")
        revisions = []
        for name in ("base", "first push", "second push"):
            self.git("commit", "-q", "--allow-empty", "-m", name)
            revisions.append(self.git("rev-parse", "HEAD"))
        self.base, self.first, self.head = revisions
        source = Path(__file__).parent
        for name in ("scan-secrets.sh", "redact_findings.py", "gitleaks.toml"):
            shutil.copyfile(source / name, self.toolkit / name)
        scanner = self.toolkit / "mock-scanner"
        scanner.write_text(
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "from pathlib import Path\n"
            "Path(os.environ['MOCK_SCANNER_ARGUMENTS']).write_text("
            "json.dumps(sys.argv[1:]))\n"
            "Path(sys.argv[sys.argv.index('--report-path') + 1]).write_text('[]')\n"
            "print(os.environ.get('MOCK_SCANNER_OUTPUT', 'private-scanner-output-marker'))\n"
            "sys.exit(int(os.environ['MOCK_SCANNER_EXIT']))\n"
        )
        scanner.chmod(0o700)
        self.environment["GITLEAKS_BINARY"] = str(scanner)

    def git(self, *arguments):
        return subprocess.run(
            [
                "git",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "core.hooksPath=/dev/null",
                *arguments,
            ],
            cwd=self.repository,
            env=self.environment,
            check=True,
            capture_output=True,
            text=True,
            timeout=10,
        ).stdout.strip()

    def scan(self, base, **overrides):
        self.arguments.unlink(missing_ok=True)
        result = subprocess.run(
            ["bash", str(self.toolkit / "scan-secrets.sh")],
            cwd=self.repository,
            env={
                **self.environment,
                "SCAN_BASE_SHA": base,
                "SCAN_HEAD_SHA": self.head,
                **overrides,
            },
            capture_output=True,
            text=True,
            timeout=10,
        )
        self.assertNotIn("private-scanner-output-marker", result.stdout + result.stderr)
        self.assertFalse(list(self.root.glob("client-secrets.*/raw-findings.json")))
        self.assertFalse(list(self.root.glob("client-secrets.*/scanner-output")))
        return result

    def assert_range(self, expected):
        self.assertIn("--log-opts=" + expected, json.loads(self.arguments.read_text()))

    def test_push_and_full_pr_ranges_are_preserved(self):
        for base in (self.first, self.base):
            with self.subTest(base=base):
                result = self.scan(base)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assert_range(base + ".." + self.head)

    def test_missing_force_push_base_falls_back_to_available_history(self):
        result = self.scan("d" * 40)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("base commit unavailable", result.stderr)
        self.assert_range("--all")

    def test_manual_new_branch_and_absent_base_scan_all_history(self):
        for base, options in (
            (self.base, {"SCAN_FULL_HISTORY": "true"}),
            ("", {}),
            ("0" * 40, {}),
        ):
            with self.subTest(base=base, options=options):
                result = self.scan(base, **options)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assert_range("--all")

    def test_invalid_base_or_unavailable_head_still_fails(self):
        for base, options in (
            ("not-a-sha", {}),
            (self.base, {"SCAN_HEAD_SHA": "invalid"}),
            (self.base, {"SCAN_HEAD_SHA": "d" * 40}),
        ):
            with self.subTest(base=base, options=options):
                result = self.scan(base, **options)
                self.assertNotEqual(result.returncode, 0)
                self.assertFalse(self.arguments.exists())

    def test_fallback_does_not_hide_findings_or_scanner_failures(self):
        for status in (1, 2):
            with self.subTest(status=status):
                result = self.scan(
                    "d" * 40,
                    MOCK_SCANNER_EXIT=str(status),
                    MOCK_SCANNER_OUTPUT="invalid scanner configuration",
                )
                self.assertEqual(result.returncode, status, result.stderr)
                self.assert_range("--all")
                self.assertNotIn("PASS:", result.stdout)
                if status == 2:
                    self.assertIn("Gitleaks diagnostic:", result.stderr)
                    self.assertIn("invalid scanner configuration", result.stderr)
                else:
                    self.assertNotIn("invalid scanner configuration", result.stderr)

    def test_scanner_error_diagnostics_cannot_issue_workflow_commands(self):
        result = self.scan(
            self.base,
            MOCK_SCANNER_EXIT="2",
            MOCK_SCANNER_OUTPUT="invalid config\n::error::not-a-command\r\x1b[31mcontrol",
        )
        self.assertEqual(result.returncode, 2)
        self.assertNotIn("\x1b", result.stderr)
        self.assertFalse(
            any(line.startswith("::") for line in result.stderr.splitlines())
        )
        self.assertIn('Gitleaks diagnostic: "::error::not-a-command"', result.stderr)

    def test_a_missing_installed_scanner_fails_instead_of_passing(self):
        result = self.scan(self.base, GITLEAKS_BINARY="")
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse(self.arguments.exists())

    @unittest.skipUnless(os.environ.get("GITLEAKS_BINARY"), "Requires real Gitleaks")
    def test_real_scanner_config_errors_include_diagnostics_and_still_fail(self):
        (self.toolkit / "gitleaks.toml").write_text("invalid = [\n")
        result = self.scan(self.base, GITLEAKS_BINARY=os.environ["GITLEAKS_BINARY"])
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("Gitleaks diagnostic:", result.stderr)
        self.assertIn("config", result.stderr.lower())
        self.assertNotIn("PASS:", result.stdout)

    @unittest.skipUnless(os.environ.get("GITLEAKS_BINARY"), "Requires real Gitleaks")
    def test_real_fallback_detects_a_secret_removed_from_the_latest_tree(self):
        marker = "AKIA" + "Z5W4JK3E72MNPQ36"
        fixture = self.repository / "fixture.txt"
        fixture.write_text('aws_access_key_id = "' + marker + '"\n')
        self.git("add", "fixture.txt")
        self.git("commit", "-q", "-m", "synthetic finding fixture")
        self.git("rm", "-q", "fixture.txt")
        self.git("commit", "-q", "-m", "remove fixture from latest tree")
        self.head = self.git("rev-parse", "HEAD")
        result = self.scan("d" * 40, GITLEAKS_BINARY=os.environ["GITLEAKS_BINARY"])
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("base commit unavailable", result.stderr)
        self.assertNotIn(marker, result.stdout + result.stderr)
        reports = list(self.root.glob("client-secrets.*/findings-redacted.json"))
        self.assertEqual(len(reports), 1)
        self.assertNotIn(marker, reports[0].read_text())
        self.assertTrue(json.loads(reports[0].read_text()))


if __name__ == "__main__":
    unittest.main()
