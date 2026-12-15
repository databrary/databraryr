# CI security and dependency maintenance

## Ownership

This repository owns every file under `.github/security`. Its policy and scanner
run from the checked-out repository and require only public third-party tools.
There are no private shared actions, registry credentials, deployment-repository
checkouts, or dependencies on another project's CI. Updates to this tooling are
reviewed and maintained here.

## Dependency updates

Dependabot checks weekly. Minor/patch updates are grouped by ecosystem; major
updates remain separate PRs. Create the custom labels `dependencies`, `python`,
`github_actions`, and `docker` before enabling updates (missing labels are ignored
by GitHub). No custom Dependabot secrets are required.

- R packages in `DESCRIPTION` remain manually maintained: Dependabot does not
  support R. Review package compatibility and run R CMD check when updating them.
- Dependabot maintains GitHub Actions, the Python requirements used only by the
  workflow-policy helper, and the Gitleaks image. These Python requirements are
  independent CI tooling, not R package dependencies.
- The scanner image is recorded in this directory's one-line Dockerfile; the
  launcher runs that exact image rather than building an application image.

## Checks

`CI Security` runs on every PR, on pushes to the configured main/staging/development
branches, and manually. Its checks are:

- **Workflow supply-chain policy**: full SHA pins for external actions, digest
  pins for Docker actions, no prohibited changed-files action, no broad secret
  environments, minimal declared permissions, and checkout credentials disabled.
  Local helper tests, actionlint, and shellcheck run in the same job.
- **Gitleaks**: scans every commit in the PR base-to-head or push before-to-after
  range. Manual runs scan all reachable history. Missing/zero bases also scan
  available history, while invalid revisions and scanner errors fail the check.
  Tests include a synthetic credential removed from the latest tree, so scanning
  only the working tree cannot accidentally pass.

The scanner image is pinned by tag and verified digest in `Dockerfile`. The
container has network disabled, runs as the runner's user, and receives a read-only
repository/configuration plus only its own report directory for writes. No host
environment or tokens are forwarded into it. Logs show finding locations only;
raw scanner output/reports are removed, and reports are not uploaded automatically.
Inline allow comments and `.gitleaksignore` do not bypass the scan. Native GitHub
secret scanning complements this check.

## Credentials and publishing

No new custom token is needed. The built-in read-only GitHub token is scoped to
R setup/dependency steps. Existing authenticated Codecov uploads get
`CODECOV_TOKEN` only on same-repository human PRs. Fork and Dependabot PRs use
public tokenless uploads; their tests and coverage calculations still run.

Documentation builds run with read permissions. A separate deployment job gets
`contents: write` and passes its token only to the pinned Pages deployment action.
Automatic builds accept successful R-CMD-check runs only from pushes to this
repository's `main`/`master`, never PR or fork checks. Releases and deliberate
manual runs remain supported. The deployment consumes only this workflow run's
built documentation artifact.

The existing R check matrix, lint, and coverage tests remain in place. Live API
tests retain their existing skip behavior when credentials are absent.

## Local verification

```bash
python3 -m venv /tmp/databraryr-ci-security
/tmp/databraryr-ci-security/bin/pip install -r .github/security/requirements.txt
/tmp/databraryr-ci-security/bin/python -B .github/security/check_workflows.py
/tmp/databraryr-ci-security/bin/python -B -m unittest discover -s .github/security -p 'test_*.py' -v
```

With a local Linux Docker daemon, run the real scanner (exit 1 means findings;
other nonzero exits mean an incomplete scan):

```bash
DOCKER_HOST=unix:///var/run/docker.sock \
GITLEAKS_BINARY="$PWD/.github/security/run-gitleaks.sh" \
SCAN_FULL_HISTORY=true bash .github/security/scan-secrets.sh
```

A native Gitleaks 8.30.1 binary can also be supplied through `GITLEAKS_BINARY`.
Run `actionlint`, `shellcheck .github/security/*.sh`, and `git diff --check` when
editing workflows or helpers. Never run release or Pages publication commands as
part of local verification.

## Initial history audit

The initial full-history scan reported four locations in
`tests/testthat/helper-auth.R` at commit
`7ac22e09d6dab0cf25f4f5f5f2ec6b22a684de55` (lines 12, 14, 18, and 20).
They contain two distinct historical values: a password and a client secret,
each appearing twice. Current code reads credentials from environment variables
and no longer has these hard-coded fallbacks.

[The findings record](initial-history-findings.json) contains locations only; it
is not an allowlist and has no effect on scan results. Repository owners must
confirm that both credentials were revoked/rotated. Their validity cannot be
determined from Git history, and this preparation does not try them against an
API. No secret values were logged or placed in reports. Full-history scans remain
blocking on these entries; incremental scans of changes that do not introduce
credentials are independent of this historical finding. No paths or rules have
been excluded, and Git history has not been rewritten.

R is not installed in the preparation environment. Workflow/security validation
runs locally; the existing R package matrix must run on GitHub after publication.

## Preparation validation

Workflow policy, actionlint, shellcheck, and 26 security-helper regressions passed.
The real pinned Docker scanner passed the removed-secret fixture, including its
redaction and failure handling. A separate scan of all prepared files was clean.
The docs trigger was checked against trusted pushes, PR/fork checks, failed
checks, releases, and manual runs. R package tests need the GitHub R matrix;
no R installation or live API credentials were used locally.

## Manual publication and GitHub setup

Preparation does not commit, push, publish packages/sites, or change settings.
The preparation branch is `feature/DBAI-389-ci-security`, based on `master`.
Review tracked and untracked files before staging:

```bash
git status --short
git diff --check
git diff
git add .github
git diff --cached --stat
git diff --cached
git commit -m "ci(security): add independent dependency and security checks (DBAI-389)"
git push -u origin feature/DBAI-389-ci-security
```

Pushing requires write access to `databrary/databraryr`. If using a read-only
account, create/use your own fork and push there instead of changing the upstream:

```bash
gh repo fork databrary/databraryr --clone=false --remote=false
github_user=$(gh api user --jq .login)
git remote add personal "https://github.com/$github_user/databraryr.git"
git push -u personal feature/DBAI-389-ci-security
```

Open a PR against `databrary/databraryr:master`. Publishing this feature branch
does not run package/site delivery; merging into a delivery branch can trigger
existing release/docs workflows and is a separate operator action.

After reviewing the PR checks, configure branch protection to require
`Workflow supply-chain policy`, `Gitleaks`, and the repository's existing applicable
checks. Verify that native secret scanning, push protection, Dependabot alerts,
and Dependabot security updates are enabled. These are manual repository settings;
this preparation makes no settings changes.

After the workflow reaches the default branch, a maintainer can run a GitHub
full-history scan explicitly:

```bash
gh workflow run security.yml --repo databrary/databraryr --ref master
```

Verify the next Dependabot PR updates the expected manifest/lock and passes its
normal checks. Docker and Python updates here maintain the scanner/policy tooling;
there is no application-image vulnerability gate because this is a client library.
