# CI security checks

The `CI Security` workflow (`.github/workflows/security.yml`) runs on every pull
request, on pushes to `master`, `main`, `staging` and `development`, and on
manual runs.

The other Databrary repositories run the same two checks through shared actions
in private NYU-Databrary repositories. This public repository cannot use those
actions, so it keeps its own copy of the tooling in this directory. A fix to the
shared actions may need to be repeated here.

## Checks

**Workflow supply-chain policy** (`check_workflows.py`) fails when a workflow:

- uses an external action that is not pinned to a full commit SHA, or a Docker
  action that is not pinned to a digest
- uses `tj-actions/changed-files`
- puts a secret or `github.token` in a workflow-level or job-level `env`
  (credentials belong on the step that needs them)
- has no explicit `permissions`, or grants write access at workflow level
  (grant it on the job that needs it)
- checks out code without `persist-credentials: false`

The same job runs the helper tests, actionlint and shellcheck.

**Gitleaks** (`scan-secrets.sh`) scans the commits a pull request or push adds.
A manual run scans all history. If the base commit is missing, for example after
a force push, it scans all history. The scanner runs from the image pinned in
`Dockerfile`, with no network and no credentials. Logs show the location of a
finding, never its value. Inline `gitleaks:allow` comments and `.gitleaksignore`
are ignored. The only way to exempt a finding is an allowlist in `gitleaks.toml`.

## Known history finding

Commit `7ac22e0` added staging credentials (a password and an OAuth client
secret) to `tests/testthat/helper-auth.R`. Later commits removed them, but they
remain in the public history. `gitleaks.toml` exempts that one file in that one
commit, so full-history scans can pass. A secret in any other commit or file
still fails the scan.

The credentials must be rotated before this exemption is merged.

## Credentials

R setup steps get the built-in read-only token as `GITHUB_PAT`. The coverage
workflow passes `CODECOV_TOKEN` only on pull requests from branches in this
repository. Fork and Dependabot pull requests upload to Codecov without a token.

The pkgdown site is built without write access. A separate deploy job gets
`contents: write` and publishes only the site built in the same run. Automatic
builds run only after a successful R-CMD-check on a push to `main` or `master` in
this repository, never after a pull request. Releases and manual runs also build
the site.

## Dependency updates

Dependabot opens weekly pull requests against `development` for GitHub Actions,
the Python packages in `requirements.txt` (used only by the security tooling)
and the Gitleaks image in `Dockerfile`. Minor and patch updates are grouped;
major updates come as separate pull requests. Dependabot does not support R, so
the packages in `DESCRIPTION` are updated by hand.

## Running the checks locally

```bash
venv="${TMPDIR:-/tmp}/databraryr-ci-security"
python3 -m venv "$venv"
"$venv/bin/pip" install -r .github/security/requirements.txt
"$venv/bin/python" -B .github/security/check_workflows.py
"$venv/bin/python" -B -m unittest discover -s .github/security -p 'test_*.py' -v
```

To run the real scanner (needs Docker and bash 4 or later, so not the macOS
system bash):

```bash
GITLEAKS_BINARY="$PWD/.github/security/run-gitleaks.sh" \
SCAN_FULL_HISTORY=true bash .github/security/scan-secrets.sh
```

Exit code 1 means findings. Any other nonzero exit code means the scan did not
complete.

To scan all history on GitHub:

```bash
gh workflow run security.yml --repo databrary/databraryr --ref development
```
