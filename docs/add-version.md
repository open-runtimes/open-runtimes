# How to Add a Runtime Version

This guide shows how to add a new version to an existing runtime using Bun 1.4 as an example.

Most new versions don't need this by hand: the [runtime lifecycle workflow](../.github/workflows/runtime-lifecycle.yml) checks upstream daily and opens a pull request per new release line (branch `runtime-lifecycle/<runtime>-<version>`), as a draft with a TODO list when it can't settle something itself, such as a base image or a build arg. See [Runtime lifecycle](#runtime-lifecycle) below.

## Required Changes

Adding a version is a config-only change to `ci/runtimes.toml`, plus regenerating the bake file.

### 1. Add the version to the test list

Add the new version to the `versions` array (newer versions first):

```diff
[bun]
entry = "tests.ts"
-versions = ["1.3", "1.2", "1.1", "1.0"]
+versions = ["1.4", "1.3", "1.2", "1.1", "1.0"]
# ...
```

### 2. Add the version to the build table

Add a matching entry under `[bun.build.versions]` (newer versions first):

```diff
[bun.build.versions]
+"1.4" = { base = "oven/bun:1.4.0-alpine", eol = false }
"1.3" = { base = "oven/bun:1.3.8-alpine", eol = false }
# ...
```

Always pin the most accurate base image version available, including patch version, linux distro, and its version. You can search what's available on [Docker Hub](https://hub.docker.com/).

`eol` is required: the upstream end-of-life date as `"YYYY-MM-DD"`, or `false` when upstream publishes none for the line (Bun, Dart, Flutter, Swift). Write it with `bun ci/lifecycle.ts eol` rather than by hand.

Optional per-version keys:

| Key         | Purpose                                                                  |
|-------------|--------------------------------------------------------------------------|
| `args`      | Build args for the runtime's `runtimes/<runtime>/Dockerfile` (e.g. `PNPM_VERSION`) |
| `platforms` | Override the published platforms for this version                        |
| `version_dir` | Overlay directory under `runtimes/<runtime>/versions/` when it differs from the version name (e.g. python `ml-3.13`) |
| `build_base`  | Builder-stage base image when it differs from `base` (php only)        |

If the version needs extra files baked into the image (custom `build.gradle`, different sources), put them in `runtimes/<runtime>/versions/<version>/` — they overlay `versions/latest/` during the image build.

### 3. Regenerate docker-bake.json

```bash
bun ci/bake.ts
```

CI rejects the change if `docker-bake.json` is out of date or if the test and build version lists drift apart.

### 4. Test locally (optional)

```bash
make test ID=bun-1.4
```

## Runtime lifecycle

`bun ci/lifecycle.ts` compares `ci/runtimes.toml` with public upstream data; `ci/lifecycle/policy.ts` says where each runtime's data comes from.

| Command | What it does |
|---------|--------------|
| `bun ci/lifecycle.ts check` | Offline: every build version has a valid `eol` (runs in CI) |
| `bun ci/lifecycle.ts report` | Fetches upstream and prints new lines, `eol` values that differ from upstream, and versions past or within 90 days of EOL. Writes nothing |
| `bun ci/lifecycle.ts eol` | Writes upstream EOL dates into `ci/runtimes.toml` |
| `bun ci/lifecycle.ts sync` | CI only: the report, the rolling EOL issue, and pull requests |

A fetch that fails, or returns a payload in an unexpected shape, fails the run; an EOL date is never inferred from missing data. Kotlin's EOL is the earlier of Kotlin's and its base JDK's.

The scheduled run keeps one issue labelled `runtime-lifecycle` listing the versions past or near EOL, and comments on it when a version crosses into either. Versions past EOL keep being built; removing one is a separate decision.

The workflow pushes branches and opens pull requests with its `GITHUB_TOKEN`, which needs "Allow GitHub Actions to create and approve pull requests" in the repository settings. Such a pull request's test run is held for approval, so the workflow approves it, and the checks show on the pull request. If no held run appears, it dispatches `test.yaml` on the branch instead. With the repository variable `RUNTIME_LIFECYCLE_APP_CLIENT_ID` and secret `RUNTIME_LIFECYCLE_APP_PRIVATE_KEY` set (an app with Contents and Pull requests read/write), it uses the app's token, whose pull requests trigger the tests like any other. Base-image patch bumps are not part of this workflow.

To take over a lifecycle branch, push a commit of your own: the workflow stops touching it. To decline a line, close its pull request: it is never reopened. See [AGENTS.md](../AGENTS.md) for the rest.
