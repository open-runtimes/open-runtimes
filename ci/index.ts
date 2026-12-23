// Generates the GitHub Actions test matrix from ci/runtimes.toml, filtered by
// changed files. Each matrix entry is a runtime ID consumed by `bun ci/test.ts`.

import { appendFileSync } from 'fs';
import { runtimes, generateRuntimeObject, type Entry } from './common';

let perRuntime = true;
const matrix: Entry[] = [];
// Files that change neither an image nor a test: docs, agent instructions, and
// the CI tooling that doesn't build or test runtimes (its own tests run in the
// prepare job). A change made only of these tests no runtime.
const IGNORED_PREFIXES = ['docs/', '.claude/', 'ci/lifecycle'];
const IGNORED_FILES = ['.github/workflows/runtime-lifecycle.yml', '.github/workflows/publish.yaml', 'renovate.json', 'LICENSE', '.gitignore'];
const ignored = (file: string): boolean =>
    IGNORED_PREFIXES.some((prefix) => file.startsWith(prefix))
    || IGNORED_FILES.includes(file)
    || (!file.includes('/') && file.endsWith('.md'));
const files = (process.env.ALL_CHANGED_FILES ?? '').split(' ').filter((file) => file !== '' && !ignored(file));
const folders = getFolders(files);

// A change that only edits runtime entries in ci/runtimes.toml, with the
// regenerated docker-bake.json and per-version overlays, tests the runtimes
// whose entries changed (and what runs on them), not every runtime.
const TOML = 'ci/runtimes.toml';
const changedEntries = files.includes(TOML)
    && files.every((file) => file === TOML || file === 'docker-bake.json' || file.startsWith('runtimes/') || file.startsWith('tests/resources/functions/'))
    ? changedRuntimeEntries()
    : null;
if (changedEntries !== null) {
    folders.push(...getFolders(files.filter((file) => file !== TOML && file !== 'docker-bake.json')), ...changedEntries);
}

for (const file of changedEntries !== null ? [] : files) {
    if (file.startsWith("runtimes/")) {
        continue;
    } else if (file.startsWith("tests/resources/functions/")) {
        continue;
    } else {
        perRuntime = false;
        break;
    }
}

let isGlobal = false;

// Global folders
if (['ci', '.github', 'helpers', 'docker'].some(path => folders.includes(path))) {
    isGlobal = true;
}

// Global files
if (['tests/Base.php', 'tests/CSR.php', 'tests/SSR.php', 'tests/Serverless.php', 'tests/compose.yaml', 'docker-bake.hcl', 'docker-bake.json'].some(file => files.includes(file))) {
    isGlobal = true;
}

// Test all in case of CI or Test file changes
if (isGlobal && changedEntries === null) {
    perRuntime = false;
}

if (perRuntime) {
    folders.forEach((folder) => {
        if (runtimes[folder] !== undefined) {
            matrix.push(...generateRuntimeObject(runtimes[folder], folder));
        }

        const dependingRuntimes: string[] = [];
        Object.keys(runtimes).forEach((name) => {
            if ((runtimes[name].runtime?.name ?? '') === folder) {
                dependingRuntimes.push(name);
            }
        });

        for (const runtime of dependingRuntimes) {
            matrix.push(...generateRuntimeObject(runtimes[runtime], runtime));
        }
    });
} else {
    for (const [key, runtime] of Object.entries(runtimes)) {
        matrix.push(...generateRuntimeObject(runtime, key));
    }
}

const uniqueMatrix: Record<string, any>[] = [];
const uniqueKeys: string[] = [];
for (const entry of matrix) {
    const key = entry.ID;

    if (!entry.TEST_CLASS) {
        continue;
    }

    if (!uniqueKeys.includes(key)) {
        uniqueKeys.push(key);
        uniqueMatrix.push({ ID: entry.ID, REPORT_SIZE: entry.REPORT_SIZE });
    }
}
appendFileSync(process.env.GITHUB_OUTPUT ?? '', `matrix=${JSON.stringify({ include: uniqueMatrix })}`);

function getFolders(changes: string[]): string[] {
    const folders = new Set();

    changes.forEach((change) => {
        let folder = change;

        if (change.indexOf('runtimes') === 0) {
            folder = change.replace('runtimes/', '');
        }

        if (change.indexOf('tests') === 0) {
            folder = change.replace('tests/resources/functions/', '');
        }

        folders.add(folder.slice(0, folder.indexOf('/')));
    });

    return Array.from(folders) as string[];
}

// The top-level runtimes.toml entries that differ from the base branch, or
// null when anything else changed (or the base can't be read), which tests
// everything.
function changedRuntimeEntries(): string[] | null {
    const base = process.env.BASE_REF || 'main';
    const mergeBase = Bun.spawnSync(['git', 'merge-base', 'HEAD', `origin/${base}`]);
    const show = mergeBase.exitCode === 0 ? Bun.spawnSync(['git', 'show', `${mergeBase.stdout.toString().trim()}:${TOML}`]) : null;
    if (!show || show.exitCode !== 0) {
        console.log(`Can't read ${TOML} at the base of origin/${base}; testing everything.`);
        return null;
    }

    const before = Bun.TOML.parse(show.stdout.toString()) as Record<string, unknown>;
    const after = runtimes as unknown as Record<string, unknown>;
    const keys = [...new Set([...Object.keys(before), ...Object.keys(after)])]
        .filter((key) => JSON.stringify(before[key]) !== JSON.stringify(after[key]));

    // A runtime entry is a table with a test class. A removed entry, or a
    // changed top-level key that isn't a runtime before and after, can affect anything.
    const isRuntime = (value: unknown): boolean =>
        typeof value === 'object' && value !== null && typeof (value as { test?: unknown }).test === 'string';
    if (keys.some((key) => !isRuntime(after[key]) || (before[key] !== undefined && !isRuntime(before[key])))) {
        console.log(`${TOML} changes more than runtime entries (${keys.join(', ')}); testing everything.`);
        return null;
    }
    console.log(`${TOML} changes only: ${keys.join(', ') || 'none'}.`);
    return keys;
}
