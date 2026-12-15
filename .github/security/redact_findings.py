#!/usr/bin/env python3
"""Keep finding locations, never secret values, matches or commit messages."""

import argparse
import json
import sys
from pathlib import Path

FIELDS = ("RuleID", "File", "StartLine", "EndLine", "Commit", "Fingerprint")


def redact(findings):
    if not isinstance(findings, list):
        raise ValueError("Expected a secret-scan finding list")
    if any(not isinstance(finding, dict) for finding in findings):
        raise ValueError("Invalid secret-scan finding")
    return [
        {field: finding[field] for field in FIELDS if field in finding}
        for finding in findings
    ]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("report", type=Path)
    parser.add_argument("--log-locations", action="store_true")
    args = parser.parse_args()
    try:
        findings = redact(json.loads(args.source.read_text(encoding="utf-8")))
        args.report.write_text(json.dumps(findings, indent=2) + "\n", encoding="utf-8")
    except (OSError, ValueError):
        print("ERROR: could not sanitize secret-scan findings", file=sys.stderr)
        return 2
    if args.log_locations:
        for finding in findings:
            # JSON escaping and a fixed prefix prevent filenames becoming CI commands.
            print("Finding: " + json.dumps(finding, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
