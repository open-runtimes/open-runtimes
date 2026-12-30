# Open Runtimes

Runtime images for serverless functions and SSR sites, published as `openruntimes/<runtime>:v5-<version>`. Every runtime and version is declared in `ci/runtimes.toml`. The test matrix, image builds and runtime lifecycle all read that file.

## Layout

- `ci/runtimes.toml`: each runtime's test config, its test `versions` list, and `[<runtime>.build.versions]`, one entry per published image (`base`, `args`, `eol`, ...).
- `ci/bake.ts`: generates `docker-bake.json` from the build tables. `docker-bake.json` is committed; never edit it by hand.
- `ci/test.ts`: builds and tests one runtime (`bun ci/test.ts node-25`, `bun ci/test.ts next-js`).
- `ci/index.ts`: builds the CI matrix from the changed files. A change that only edits entries in `ci/runtimes.toml` (with `docker-bake.json` and per-version overlays) tests the runtimes whose entries changed, plus the ones that run on them, such as the Node frameworks. Docs, `*.md` at the root, `.claude/`, the lifecycle tooling (`ci/lifecycle*`, `runtime-lifecycle.yml`), `publish.yaml`, `renovate.json`, `LICENSE` and `.gitignore` test no runtime. Any other change under `ci/`, `.github/`, `helpers/` or `docker/` tests every runtime.
- `ci/lifecycle.ts` and `ci/lifecycle/`: the runtime lifecycle, described below.
- `runtimes/<runtime>/versions/<version>/`, `tests/resources/functions/<runtime>/<version>/`: per-version overlays.
- `docs/add-version.md`, `docs/add-runtime.md`, `docs/testing.md`: the step-by-step guides.

## Checks to run before pushing

```bash
bun ci/bake.ts --check      # docker-bake.json is current and build versions match the test lists
bun ci/lifecycle.ts check   # every build version has a valid eol
bun test ./ci               # tests of the CI scripts
```

`test.yaml` runs all three, then the runtime matrix.

## Runtime lifecycle

The `Runtime lifecycle` workflow (`.github/workflows/runtime-lifecycle.yml`) runs daily. It:

- opens a pull request for each new upstream release line, on branch `runtime-lifecycle/<runtime>-<version>`;
- keeps every build version's `eol` in line with upstream, through one PR on `runtime-lifecycle/eol-dates`;
- keeps one issue labelled `runtime-lifecycle` that lists versions past EOL or within 90 days of it.

`ci/lifecycle/policy.ts` says, per runtime, where upstream data comes from, which lines are proposed, and how a new entry's base is chosen.

| Command | Use |
|---|---|
| `bun ci/lifecycle.ts report` | See what upstream has that the toml doesn't. Fetches only and writes nothing; start here when asked what's new or past EOL |
| `bun ci/lifecycle.ts eol` | Write upstream EOL dates into `ci/runtimes.toml` |
| `bun ci/lifecycle.ts check` | Offline validation of the `eol` fields |
| `bun ci/lifecycle.ts sync` | CI only: opens and updates the PRs and the issue |

### Rules

- **`eol` is required** on every build version: `"YYYY-MM-DD"`, or `false` when upstream publishes no EOL for the line. Write it with `bun ci/lifecycle.ts eol`, never from memory.
- **Never remove a build version because it is past EOL.** Images keep being rebuilt until Appwrite removes the version; removal is a separate, human decision.
- **Pin the most specific base tag** (patch version and distro), as the existing entries do.
- **Lifecycle code must fail loudly on bad data.** Never infer an EOL from missing data. A fetch error or an unexpected response shape fails the run.

### Working with lifecycle pull requests

- **A ready PR** has everything a hand-made add needs. Review it like any version add: CI must build and test the new version, and the formatter check runs on the newest version only.
- **A draft PR** lists TODOs the workflow couldn't settle, such as a base image, a version-sensitive build arg, or an overlay file. Fix them on the branch, then mark it ready.
- **To take over a branch,** push a commit of your own. The workflow stops touching a branch with any commit not made by `github-actions[bot]`.
- **To decline a line,** close its PR. A closed lifecycle PR is never reopened.
- **To add a version by hand** (as #626 and #627 did), open a PR whose title or branch names the runtime and line. The workflow then skips that line.
- **A PR that conflicts with `main`** is rebuilt from `main` on the next run, as long as only the bot has committed to it.

The workflow pushes and opens PRs with `GITHUB_TOKEN`, and approves the PR's held test run so the checks show on the PR. This needs "Allow GitHub Actions to create and approve pull requests" in the repository settings. If the `RUNTIME_LIFECYCLE_APP_CLIENT_ID` variable and `RUNTIME_LIFECYCLE_APP_PRIVATE_KEY` secret are set, a GitHub App token is used instead.

### Not handled by the workflow

- **Base-image patch bumps,** such as `python:3.14.10` to `.11`. Renovate opens these (`renovate.json`): one PR per base image, changing `ci/runtimes.toml` and `docker-bake.json` together. It never moves a build version to another release line.
- **Publishing images:** `publish.yaml` runs on a release or a dispatch.
- **Anything in Appwrite:** the runtime catalog, enabling a version on Cloud, prepulling it, or docs.

## CI notes

- Docker Hub rate limits (`invalid response status 429`) fail random runtime jobs. Rerun the failed jobs before investigating.
- A PR that changes CI scripts, `.github/`, `helpers/` or `docker/` runs the whole matrix of about 135 jobs. A lifecycle PR that adds one version runs only that runtime's jobs.
