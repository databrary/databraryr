"""Exercise the scanner container's permissions and immutable image selection."""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


class ScannerContainerTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.repository = self.root / "repository with spaces"
        self.repository.mkdir()
        subprocess.run(
            ["git", "init", "-q", str(self.repository)],
            check=True,
            capture_output=True,
            timeout=10,
        )
        self.toolkit = self.root / "toolkit"
        self.toolkit.mkdir()
        source = Path(__file__).parent
        for name in ("run-gitleaks.sh", "Dockerfile"):
            shutil.copyfile(source / name, self.toolkit / name)
        self.record = self.root / "docker-arguments.json"
        executable = self.root / "docker"
        executable.write_text(
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "from pathlib import Path\n"
            "Path(os.environ['MOCK_DOCKER_ARGUMENTS']).write_text(json.dumps(sys.argv[1:]))\n"
            "sys.exit(int(os.environ.get('MOCK_DOCKER_EXIT', '0')))\n"
        )
        executable.chmod(0o700)
        self.environment = {
            **os.environ,
            "PATH": str(self.root) + os.pathsep + os.environ["PATH"],
            "MOCK_DOCKER_ARGUMENTS": str(self.record),
            "RUNNER_TEMP": str(self.root),
            "GITLEAKS_REPORT_DIRECTORY": "",
            "GITLEAKS_CONFIG_FILE": "",
        }

    def run_scanner(self, **overrides):
        return subprocess.run(
            ["bash", str(self.toolkit / "run-gitleaks.sh"), "version"],
            cwd=self.repository,
            env={**self.environment, **overrides},
            capture_output=True,
            text=True,
            timeout=10,
        )

    def test_scanner_gets_read_only_source_and_only_its_report_directory(self):
        report = self.root / "reports"
        report.mkdir()
        configuration = self.toolkit / "config.toml"
        configuration.write_text("[extend]\nuseDefault = true\n")
        result = self.run_scanner(
            GITLEAKS_REPORT_DIRECTORY=str(report),
            GITLEAKS_CONFIG_FILE=str(configuration),
            GH_TOKEN="synthetic-not-for-container",
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        arguments = json.loads(self.record.read_text())
        self.assertIn("--network=none", arguments)
        self.assertIn("--user", arguments)
        self.assertIn(f"{self.repository}:{self.repository}:ro", arguments)
        self.assertIn(f"{configuration}:{configuration}:ro", arguments)
        self.assertIn(f"{report}:{report}", arguments)
        self.assertNotIn(f"{self.root}:{self.root}", arguments)
        self.assertNotIn("--env", arguments)
        self.assertNotIn("synthetic-not-for-container", json.dumps(arguments))
        self.assertIn("@sha256:", arguments[-2])

    def test_unpinned_or_unexpected_images_do_not_start_a_container(self):
        for source in (
            "FROM ghcr.io/gitleaks/gitleaks:v8.30.1\n",
            "FROM unexpected.invalid/scanner@sha256:" + "a" * 64 + "\n",
            "FROM ghcr.io/gitleaks/gitleaks:v8.30.1@sha256:invalid\n",
            "FROM ghcr.io/gitleaks/gitleaks:v8.30.1@sha256:"
            + "a" * 64
            + "\nRUN unexpected\n",
        ):
            with self.subTest(source=source):
                (self.toolkit / "Dockerfile").write_text(source)
                result = self.run_scanner()
                self.assertNotEqual(result.returncode, 0)
                self.assertFalse(self.record.exists())

    def test_container_failures_cannot_be_reported_as_success(self):
        result = self.run_scanner(MOCK_DOCKER_EXIT="125")
        self.assertEqual(result.returncode, 125)


if __name__ == "__main__":
    unittest.main()
