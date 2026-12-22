// Upstream release lines and end-of-life dates, from public sources only.
//
// Every fetch fails on a non-200 response or a payload that doesn't have the
// shape we expect: an EOL date must never be inferred from missing data.

export interface Cycle {
    // Release line as upstream names it: "3.14", "26", "1.100"
    name: string;
    // Date the line was first released (YYYY-MM-DD), null when unknown
    released: string | null;
    // YYYY-MM-DD, or false when upstream publishes no EOL date for the line
    eol: string | false;
    // Upstream marks the line EOL; may be true with eol = false for ancient
    // lines that have no date, which a build version can never use
    isEol: boolean;
    lts: boolean;
    // Newest release in the line: "3.14.5"
    latest: string;
}

export class UpstreamError extends Error {}

const DATE = /^\d{4}-\d{2}-\d{2}$/;

export async function getJson(url: string, headers: Record<string, string> = {}): Promise<unknown> {
    const response = await fetch(url, { headers: { Accept: 'application/json', ...headers } });
    if (response.status !== 200) {
        throw new UpstreamError(`GET ${url}: HTTP ${response.status}`);
    }
    try {
        return await response.json();
    } catch {
        throw new UpstreamError(`GET ${url}: response is not JSON`);
    }
}

function fail(source: string, message: string): never {
    throw new UpstreamError(`${source}: unexpected schema: ${message}`);
}

function isObject(value: unknown): value is Record<string, any> {
    return typeof value === 'object' && value !== null && !Array.isArray(value);
}

// endoflife.date v1: https://endoflife.date/docs/api/v1/
export function parseEndoflife(product: string, payload: unknown): Cycle[] {
    const source = `endoflife.date/${product}`;
    if (!isObject(payload) || !isObject(payload.result) || !Array.isArray(payload.result.releases)) {
        fail(source, 'missing result.releases[]');
    }
    if (payload.result.releases.length === 0) {
        fail(source, 'result.releases[] is empty');
    }
    return payload.result.releases.map((release: unknown, index: number): Cycle => {
        if (!isObject(release) || typeof release.name !== 'string' || release.name === '') {
            fail(source, `releases[${index}].name is not a string`);
        }
        const at = `releases[${index}] (${release.name})`;
        if (typeof release.isEol !== 'boolean') {
            fail(source, `${at}.isEol is not a boolean`);
        }
        if (release.eolFrom !== null && !(typeof release.eolFrom === 'string' && DATE.test(release.eolFrom))) {
            fail(source, `${at}.eolFrom is neither null nor a date`);
        }
        if (release.releaseDate !== null && !(typeof release.releaseDate === 'string' && DATE.test(release.releaseDate))) {
            fail(source, `${at}.releaseDate is neither null nor a date`);
        }
        if (typeof release.isLts !== 'boolean') {
            fail(source, `${at}.isLts is not a boolean`);
        }
        const latest = isObject(release.latest) && typeof release.latest.name === 'string' ? release.latest.name : null;
        if (latest === null) {
            fail(source, `${at}.latest.name is not a string`);
        }
        return {
            name: release.name,
            released: release.releaseDate,
            eol: release.eolFrom ?? false,
            isEol: release.isEol,
            lts: release.isLts,
            latest,
        };
    });
}

export async function fetchEndoflife(product: string): Promise<Cycle[]> {
    return parseEndoflife(product, await getJson(`https://endoflife.date/api/v1/products/${product}`));
}

// "3.14.5" -> "3.14"
export function lineOf(version: string): string {
    const match = version.match(/^(\d+)\.(\d+)/);
    if (!match) {
        throw new UpstreamError(`cannot take the release line of "${version}"`);
    }
    return `${match[1]}.${match[2]}`;
}

export function compareVersions(a: string, b: string): number {
    const pa = a.split(/[._]/).map(Number);
    const pb = b.split(/[._]/).map(Number);
    for (let i = 0; i < Math.max(pa.length, pb.length); i++) {
        const diff = (pa[i] ?? -1) - (pb[i] ?? -1);
        if (diff !== 0) {
            return diff;
        }
    }
    return 0;
}

// Groups X.Y.Z releases into X.Y lines. None of these sources publish EOL
// dates, so every line is recorded with eol = false.
export function groupReleases(releases: { version: string; date: string }[]): Cycle[] {
    const lines = new Map<string, Cycle>();
    for (const { version, date } of releases) {
        const name = lineOf(version);
        const line = lines.get(name);
        if (!line) {
            lines.set(name, { name, released: date, eol: false, isEol: false, lts: false, latest: version });
            continue;
        }
        if (line.released === null || date < line.released) {
            line.released = date;
        }
        if (compareVersions(version, line.latest) > 0) {
            line.latest = version;
        }
    }
    return [...lines.values()].sort((a, b) => compareVersions(b.name, a.name));
}

const STABLE = /^\d+\.\d+\.\d+$/;

// Dart publishes the newest stable SDK as a VERSION file, and the same file
// for every release. Dart ships a minor about every three months, so the
// newest line is all a daily run needs; the .0 file dates the line.
export function parseDartVersion(payload: unknown): { version: string; date: string } {
    if (!isObject(payload) || typeof payload.version !== 'string' || !STABLE.test(payload.version)) {
        fail('dart-archive', 'version is not X.Y.Z');
    }
    if (typeof payload.date !== 'string' || !DATE.test(payload.date)) {
        fail('dart-archive', 'date is not YYYY-MM-DD');
    }
    return { version: payload.version, date: payload.date };
}

export async function fetchDart(): Promise<Cycle[]> {
    const base = 'https://storage.googleapis.com/dart-archive/channels/stable/release';
    const latest = parseDartVersion(await getJson(`${base}/latest/VERSION`));
    const line = lineOf(latest.version);
    const first = parseDartVersion(await getJson(`${base}/${line}.0/VERSION`));
    return [{ name: line, released: first.date, eol: false, isEol: false, lts: false, latest: latest.version }];
}

export function parseFlutter(payload: unknown): Cycle[] {
    if (!isObject(payload) || !Array.isArray(payload.releases)) {
        fail('flutter releases', 'missing releases[]');
    }
    const stable = payload.releases.filter((release: unknown, index: number) => {
        if (!isObject(release) || typeof release.channel !== 'string' || typeof release.version !== 'string') {
            fail('flutter releases', `releases[${index}] has no channel/version`);
        }
        if (typeof release.release_date !== 'string' || !DATE.test(release.release_date.slice(0, 10))) {
            fail('flutter releases', `releases[${index}].release_date is not a timestamp`);
        }
        return release.channel === 'stable' && STABLE.test(release.version);
    });
    if (stable.length === 0) {
        fail('flutter releases', 'no stable releases');
    }
    return groupReleases(stable.map((r: any) => ({ version: r.version, date: r.release_date.slice(0, 10) })));
}

export async function fetchFlutter(): Promise<Cycle[]> {
    return parseFlutter(await getJson('https://storage.googleapis.com/flutter_infra_release/releases/releases_linux.json'));
}

export function parseSwift(payload: unknown): Cycle[] {
    if (!Array.isArray(payload) || payload.length === 0) {
        fail('swift.org releases', 'not a non-empty array');
    }
    const releases = payload.map((release: unknown, index: number) => {
        if (!isObject(release) || typeof release.name !== 'string' || typeof release.date !== 'string') {
            fail('swift.org releases', `[${index}] has no name/date`);
        }
        if (!DATE.test(release.date)) {
            fail('swift.org releases', `[${index}].date is not YYYY-MM-DD`);
        }
        // Old entries are named "5.8" rather than "5.8.0"
        const version = /^\d+\.\d+$/.test(release.name) ? `${release.name}.0` : release.name;
        return { version, date: release.date };
    });
    return groupReleases(releases.filter((r) => STABLE.test(r.version)));
}

export async function fetchSwift(): Promise<Cycle[]> {
    return parseSwift(await getJson('https://www.swift.org/api/v1/install/releases.json'));
}

// endoflife.date tracks Bun as one cycle "1", so take its minors from the
// GitHub releases (tags bun-vX.Y.Z).
export function parseBunReleases(payload: unknown): { version: string; date: string }[] {
    if (!Array.isArray(payload)) {
        fail('oven-sh/bun releases', 'not an array');
    }
    const releases: { version: string; date: string }[] = [];
    payload.forEach((release: unknown, index: number) => {
        if (!isObject(release) || typeof release.tag_name !== 'string' || typeof release.draft !== 'boolean' || typeof release.prerelease !== 'boolean') {
            fail('oven-sh/bun releases', `[${index}] has no tag_name/draft/prerelease`);
        }
        const version = release.tag_name.match(/^bun-v(\d+\.\d+\.\d+)$/)?.[1];
        if (release.draft || release.prerelease || !version) {
            return;
        }
        if (typeof release.published_at !== 'string' || !DATE.test(release.published_at.slice(0, 10))) {
            fail('oven-sh/bun releases', `[${index}].published_at is not a timestamp`);
        }
        releases.push({ version, date: release.published_at.slice(0, 10) });
    });
    return releases;
}

export async function fetchBun(): Promise<Cycle[]> {
    const headers: Record<string, string> = { 'X-GitHub-Api-Version': '2022-11-28' };
    const token = process.env.GITHUB_TOKEN ?? process.env.GH_TOKEN;
    if (token) {
        headers.Authorization = `Bearer ${token}`;
    }
    const releases: { version: string; date: string }[] = [];
    for (let page = 1; page <= 3; page++) {
        const payload = await getJson(`https://api.github.com/repos/oven-sh/bun/releases?per_page=100&page=${page}`, headers);
        releases.push(...parseBunReleases(payload));
        if ((payload as unknown[]).length < 100) {
            break;
        }
    }
    if (releases.length === 0) {
        fail('oven-sh/bun releases', 'no stable releases');
    }
    return groupReleases(releases);
}
