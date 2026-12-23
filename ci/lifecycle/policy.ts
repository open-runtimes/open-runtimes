// Where each runtime's release lines and EOL dates come from, and how a new
// line is turned into a [<runtime>.build.versions] entry.

import { fetchBun, fetchDart, fetchEndoflife, fetchFlutter, fetchSwift, type Cycle } from './upstream';

export type Track =
    // Propose every new line
    | 'all'
    // Propose only the newest new line (rolling lines: a minor every few weeks)
    | 'latest'
    // Propose a line once upstream marks it LTS
    | 'lts'
    // Never propose new lines
    | 'none';

export interface Rewrite {
    // Files under a copied overlay directory the rewrite applies to
    files: RegExp;
    from: (oldKey: string) => RegExp;
    to: (newKey: string) => string;
}

export interface Policy {
    // Name the release lines are listed under in the report
    source: string;
    fetch: () => Promise<Cycle[]>;
    // toml version key -> upstream cycle name. Identity when omitted.
    cycle?: (key: string) => string;
    // eol for every build version: from the cycle, or false where upstream
    // publishes no EOL dates at all
    eol: 'upstream' | 'none' | 'kotlin';
    track: Track;
    // How a new entry's base is chosen: the newest entry's base re-pinned to
    // the new line in its registry, or copied as is when the base is not the
    // language (Flutter installs its SDK on Debian, Kotlin runs on a JDK)
    base: 'registry' | 'copy';
    // Build args copied from the newest entry that can't be assumed to carry
    // over to a new line; a proposal that has one opens as a draft
    reviewArgs?: string[];
    // What a new line of this runtime usually needs by hand; a proposal with
    // one opens as a draft
    reviewNotes?: (key: string) => string[];
    // Build args that are set from the new line itself
    lineArgs?: (cycle: Cycle) => Record<string, string>;
    // Per-version overlay directories (runtimes/<dir>/versions/<key>,
    // tests/resources/functions/<runtime>/<key>) of the newest entry are
    // copied to the new key: verbatim, or with these rewrites. Without
    // either, a copied overlay makes the proposal a draft.
    overlay?: 'verbatim' | Rewrite[];
}

const major = (key: string) => key.split('.')[0];
const endoflife = (product: string) => () => fetchEndoflife(product);

const temurin: Policy = {
    source: 'endoflife.date/eclipse-temurin',
    fetch: endoflife('eclipse-temurin'),
    cycle: major,
    eol: 'upstream',
    track: 'all',
    base: 'registry',
    overlay: [{ files: /\.gradle$/, from: (old) => new RegExp(`VERSION_${old}\\b`, 'g'), to: (key) => `VERSION_${key}` }],
};

export const policies: Record<string, Policy> = {
    node: {
        source: 'endoflife.date/nodejs',
        fetch: endoflife('nodejs'),
        cycle: major,
        eol: 'upstream',
        // From Node 27 every major becomes LTS; add it at LTS promotion
        track: 'lts',
        base: 'registry',
    },
    deno: {
        source: 'endoflife.date/deno',
        fetch: endoflife('deno'),
        // Deno 1.x is a single cycle "1" upstream
        cycle: (key) => (key.startsWith('1.') ? '1' : key),
        eol: 'upstream',
        track: 'latest',
        base: 'registry',
    },
    python: {
        source: 'endoflife.date/python',
        fetch: endoflife('python'),
        eol: 'upstream',
        track: 'all',
        base: 'registry',
    },
    'python-ml': {
        source: 'endoflife.date/python',
        fetch: endoflife('python'),
        eol: 'upstream',
        // Curated subset of python with its own requirements per line
        track: 'none',
        base: 'registry',
    },
    dart: {
        source: 'dart-archive VERSION',
        fetch: fetchDart,
        eol: 'none',
        track: 'latest',
        base: 'registry',
        overlay: 'verbatim',
    },
    flutter: {
        source: 'flutter_infra_release releases_linux.json',
        fetch: fetchFlutter,
        eol: 'none',
        track: 'all',
        base: 'copy',
        lineArgs: (cycle) => ({ FLUTTER_VERSION: cycle.latest }),
    },
    ruby: {
        source: 'endoflife.date/ruby',
        fetch: endoflife('ruby'),
        eol: 'upstream',
        track: 'all',
        base: 'registry',
        overlay: 'verbatim',
    },
    rust: {
        source: 'endoflife.date/rust',
        fetch: endoflife('rust'),
        // Every minor reaches EOL when the next ships, six weeks later
        eol: 'upstream',
        track: 'latest',
        base: 'registry',
    },
    php: {
        source: 'endoflife.date/php',
        fetch: endoflife('php'),
        eol: 'upstream',
        track: 'all',
        base: 'registry',
        reviewArgs: ['PHP_SWOOLE_VERSION'],
        // PHP 8.5 made OPcache built in, so `docker-php-ext-install opcache` fails there
        reviewNotes: (key) => [
            `\`runtimes/php/Dockerfile\` and \`runtimes/php/build.dockerfile\` compile extensions (opcache, sockets, Swoole) for every version; check they build on php ${key} and branch on the version where they don't.`,
        ],
    },
    swift: {
        source: 'swift.org releases.json',
        fetch: fetchSwift,
        eol: 'none',
        track: 'latest',
        base: 'registry',
        overlay: [{ files: /Package\.swift$/, from: () => /swift-tools-version:[\d.]+/g, to: (key) => `swift-tools-version:${key}` }],
    },
    kotlin: {
        source: 'endoflife.date/kotlin',
        fetch: endoflife('kotlin'),
        // The earlier of Kotlin's date and its base JDK's
        eol: 'kotlin',
        track: 'latest',
        base: 'copy',
        overlay: [{ files: /\.gradle$/, from: (old) => new RegExp(`version '${old.replace('.', '\\.')}\\+'`, 'g'), to: (key) => `version '${key}+'` }],
    },
    java: temurin,
    cpp: {
        // Language standards, built on Alpine's toolchain
        source: 'none',
        fetch: async () => [],
        eol: 'none',
        track: 'none',
        base: 'registry',
    },
    dotnet: {
        source: 'endoflife.date/dotnet',
        fetch: endoflife('dotnet'),
        cycle: (key) => key.replace(/\.0$/, ''),
        eol: 'upstream',
        track: 'all',
        base: 'registry',
        overlay: [{ files: /\.csproj$/, from: (old) => new RegExp(`net${old}\\.0\\b`, 'g'), to: (key) => `net${key}.0` }],
    },
    go: {
        source: 'endoflife.date/go',
        fetch: endoflife('go'),
        eol: 'upstream',
        track: 'all',
        base: 'registry',
    },
    bun: {
        source: 'oven-sh/bun GitHub releases',
        fetch: fetchBun,
        // endoflife.date has one cycle "1" with no EOL; Bun publishes none per minor
        eol: 'none',
        track: 'latest',
        base: 'registry',
    },
    static: {
        source: 'none',
        fetch: async () => [],
        eol: 'none',
        track: 'none',
        base: 'registry',
    },
};

// The JDK an image runs on, for Kotlin's effective EOL
export function jdkOf(base: string): string | null {
    return base.match(/^eclipse-temurin:(\d+)[._]/)?.[1] ?? null;
}
