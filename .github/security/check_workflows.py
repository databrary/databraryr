#!/usr/bin/env python3
"""Enforce the repository's GitHub Actions supply-chain rules."""

import argparse
import re
import sys
from pathlib import Path

import yaml
from yamllint import config, linter

YAML_RULES = config.YamlLintConfig(
    "rules:\n  key-duplicates:\n    forbid-duplicated-merge-keys: true\n"
)
ACTION_REFERENCE = re.compile(r"[^/\s]+/[^@\s]+@[0-9a-f]{40}")
DOCKER_REFERENCE = re.compile(r"docker://[^@\s]+@sha256:[0-9a-f]{64}")
SECRET_REFERENCE = re.compile(
    r"\bsecrets\b|\bgithub\s*(?:\.\s*token\b|\[\s*['\"]token['\"])"
    r"|\bgithub\b(?!\s*[.\[])",
    re.IGNORECASE,
)


def contains_secret(value):
    if isinstance(value, dict):
        return any(contains_secret(item) for item in value.values())
    if isinstance(value, list):
        return any(contains_secret(item) for item in value)
    return isinstance(value, str) and bool(SECRET_REFERENCE.search(value))


def check_environment(environment, location):
    if contains_secret(environment):
        return [f"{location}: credentials must be scoped to the consuming step"]
    return []


def check_uses(reference, location):
    if not isinstance(reference, str):
        return [f"{location}: uses must be a string"]
    if reference.startswith("./"):
        return []
    action = reference.partition("@")[0].lower()
    if action == "tj-actions/changed-files" or action.startswith(
        "tj-actions/changed-files/"
    ):
        return [f"{location}: tj-actions/changed-files is not permitted"]
    pattern = (
        DOCKER_REFERENCE if reference.startswith("docker://") else ACTION_REFERENCE
    )
    if not pattern.fullmatch(reference):
        return [
            f"{location}: pin the action to a full commit SHA "
            "(Docker actions need a digest)"
        ]
    return []


def check_steps(steps, location):
    if not isinstance(steps, list):
        return [f"{location}: steps must be a list"]
    errors = []
    for index, step in enumerate(steps):
        if not isinstance(step, dict):
            errors.append(f"{location}: step {index} must be a mapping")
        elif "uses" in step:
            errors.extend(check_uses(step["uses"], f"{location}: step {index}"))
            options = step.get("with", {})
            action = str(step["uses"]).partition("@")[0].lower()
            if action == "actions/checkout" and options.get(
                "persist-credentials"
            ) not in (False, "false"):
                errors.append(f"{location}: checkout credentials must not persist")
            if action == "docker/build-push-action" and contains_secret(
                options.get("build-args", "")
            ):
                errors.append(f"{location}: pass build credentials as BuildKit secrets")
    return errors


def check_composite_action(document, location):
    if not isinstance(document, dict) or not isinstance(document.get("runs"), dict):
        return [f"{location}: expected action metadata"]
    if document["runs"].get("using") != "composite":
        return [f"{location}: expected a composite action"]
    return check_steps(document["runs"].get("steps"), location)


def check_workflow(document, location):
    errors = []
    if not isinstance(document, dict):
        return [f"{location}: expected a workflow mapping"]
    permissions = document.get("permissions")
    if not isinstance(permissions, dict):
        errors.append(f"{location}: declare explicit, minimal workflow permissions")
    elif any(value not in ("read", "none") for value in permissions.values()):
        errors.append(
            f"{location}: grant write permissions only to jobs that require them"
        )
    errors.extend(check_environment(document.get("env", {}), location))
    jobs = document.get("jobs")
    if not isinstance(jobs, dict) or not jobs:
        return errors + [f"{location}: jobs must be a nonempty mapping"]
    for name, job in jobs.items():
        job_location = f"{location}: jobs.{name}"
        if not isinstance(job, dict):
            errors.append(f"{job_location}: expected a job mapping")
            continue
        errors.extend(check_environment(job.get("env", {}), job_location))
        if isinstance(job.get("permissions"), str):
            errors.append(
                f"{job_location}: use a permission mapping, not read-all/write-all"
            )
        if "uses" in job:
            errors.extend(check_uses(job["uses"], job_location))
        errors.extend(check_steps(job.get("steps", []), job_location))
    return errors


def check_repository(root):
    errors: list[str] = []
    actions = root / ".github/actions"
    paths = sorted(
        set((root / ".github/workflows").glob("*.yml"))
        | set((root / ".github/workflows").glob("*.yaml"))
        | set(actions.rglob("action.yml"))
        | set(actions.rglob("action.yaml"))
    )
    if not paths:
        return ["No GitHub Actions workflows found"]
    for path in paths:
        source = path.read_text(encoding="utf-8")
        problems = list(linter.run(source, YAML_RULES))
        if problems:
            errors.extend(
                f"{path.name}:{problem.line}:{problem.column}: {problem.desc}"
                for problem in problems
            )
            continue
        try:
            document = yaml.load(source, Loader=yaml.BaseLoader)
        except yaml.YAMLError:
            errors.append(f"{path.name}: invalid YAML")
            continue
        checker = (
            check_composite_action if path.is_relative_to(actions) else check_workflow
        )
        errors.extend(checker(document, str(path.relative_to(root))))
    return errors


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root", type=Path, default=Path(__file__).resolve().parents[2]
    )
    args = parser.parse_args()
    errors = check_repository(args.root)
    for error in errors:
        print(f"ERROR: {error}", file=sys.stderr)
    if errors:
        return 1
    print("PASS: workflow actions, credential scope and permissions")
    return 0


if __name__ == "__main__":
    sys.exit(main())
