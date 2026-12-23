// Picks the base image tag for a new release line by re-pinning the newest
// entry's base to that line: "python:3.15.2-alpine3.24" -> "python:3.16.1-alpine3.24".

import { getJson, UpstreamError } from './upstream';

export interface Tag {
    name: string;
    // "linux/amd64", "linux/arm64"; null when the registry didn't say
    platforms: string[] | null;
}

export interface Template {
    image: string;
    prefix: string;
    suffix: string;
}

const escape = (value: string) => value.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

// Splits a base into the parts around the version of `key`:
// ("node:26.15.1-alpine3.24", "26") -> { image: "node", prefix: "", suffix: "-alpine3.24" }
export function templateOf(base: string, key: string): Template | null {
    const colon = base.lastIndexOf(':');
    if (colon === -1) {
        return null;
    }
    const image = base.slice(0, colon);
    const tag = base.slice(colon + 1);
    const match = tag.match(new RegExp(`(^|[^\\d.])(${escape(key)}(?:[._]\\d+)*)(?![\\d.])`));
    if (!match || match.index === undefined) {
        return null;
    }
    const start = match.index + match[1].length;
    return { image, prefix: tag.slice(0, start), suffix: tag.slice(start + match[2].length) };
}

// The suffix with its distro release left open: "-alpine3.24" also accepts
// "-alpine3.25" when upstream has moved on.
export function relaxedSuffix(suffix: string): string | null {
    const match = suffix.match(/^(.*alpine-?3\.)\d+(.*)$/);
    return match ? `${escape(match[1])}(\\d+)${escape(match[2])}` : null;
}

// Orders tag versions, where "_" starts a build number (Temurin: "28_36" is
// 28.0.0+36, older than "28.0.1_9"). Between equal versions the more specific
// tag wins: "6.4.0" over the floating "6.4".
export function compareTagVersions(a: string, b: string): number {
    const parse = (v: string) => {
        const [main, build] = v.split('_');
        return { parts: main.split('.').map(Number), build: build === undefined ? -1 : Number(build) };
    };
    const pa = parse(a);
    const pb = parse(b);
    for (let i = 0; i < Math.max(pa.parts.length, pb.parts.length); i++) {
        const diff = (pa.parts[i] ?? 0) - (pb.parts[i] ?? 0);
        if (diff !== 0) {
            return diff;
        }
    }
    return pa.build - pb.build || pa.parts.length - pb.parts.length;
}

export interface Pick {
    tag: string;
    // The distro release differs from the newest entry's
    relaxed: boolean;
}

// The highest tag of the new line: exact suffix first, then the newest
// distro release of the same distro. Tags with letters in the version
// (rc, beta, preview) never match.
export function pickTag(tags: string[], template: Template, key: string): Pick | null {
    const version = `(${escape(key)}(?:[._]\\d+)*)`;
    const exact = new RegExp(`^${escape(template.prefix)}${version}${escape(template.suffix)}$`);
    const best = (candidates: { tag: string; version: string; distro: number }[]) =>
        candidates.sort((a, b) => compareTagVersions(b.version, a.version) || b.distro - a.distro)[0]?.tag ?? null;

    const exactMatches = tags.flatMap((tag) => {
        const m = tag.match(exact);
        return m ? [{ tag, version: m[1], distro: 0 }] : [];
    });
    const exactPick = best(exactMatches);
    if (exactPick) {
        return { tag: exactPick, relaxed: false };
    }

    const suffix = relaxedSuffix(template.suffix);
    if (!suffix) {
        return null;
    }
    const relaxed = new RegExp(`^${escape(template.prefix)}${version}${suffix}$`);
    const relaxedMatches = tags.flatMap((tag) => {
        const m = tag.match(relaxed);
        return m ? [{ tag, version: m[1], distro: Number(m[2]) }] : [];
    });
    const relaxedPick = best(relaxedMatches);
    return relaxedPick ? { tag: relaxedPick, relaxed: true } : null;
}

function isDockerHub(image: string): boolean {
    const first = image.split('/')[0];
    return !image.includes('/') || !(first.includes('.') || first.includes(':') || first === 'localhost');
}

function platformOf(os: string, architecture: string, variant?: string | null): string {
    return architecture === 'arm' && variant ? `${os}/arm/${variant}` : `${os}/${architecture}`;
}

async function dockerHubTags(image: string, filter: string): Promise<Tag[]> {
    const [namespace, repository] = image.includes('/') ? image.split('/', 2) : ['library', image];
    const tags: Tag[] = [];
    let url: string | null = `https://hub.docker.com/v2/namespaces/${namespace}/repositories/${repository}/tags?name=${encodeURIComponent(filter)}&page_size=100`;
    for (let page = 0; url && page < 10; page++) {
        const payload = (await getJson(url)) as any;
        if (!payload || !Array.isArray(payload.results)) {
            throw new UpstreamError(`Docker Hub ${image}: unexpected schema: missing results[]`);
        }
        for (const result of payload.results) {
            if (typeof result?.name !== 'string') {
                throw new UpstreamError(`Docker Hub ${image}: unexpected schema: tag without name`);
            }
            const images = Array.isArray(result.images) ? result.images : [];
            tags.push({
                name: result.name,
                platforms: images.filter((i: any) => i.os && i.architecture && i.architecture !== 'unknown').map((i: any) => platformOf(i.os, i.architecture, i.variant)),
            });
        }
        url = typeof payload.next === 'string' ? payload.next : null;
    }
    return tags;
}

async function registryV2Tags(image: string): Promise<Tag[]> {
    const [host, ...path] = image.split('/');
    const payload = (await getJson(`https://${host}/v2/${path.join('/')}/tags/list`)) as any;
    if (!payload || !Array.isArray(payload.tags)) {
        throw new UpstreamError(`${image}: unexpected schema: missing tags[]`);
    }
    return payload.tags.map((name: string) => ({ name, platforms: null }));
}

export async function registryPlatforms(image: string, tag: string): Promise<string[]> {
    if (isDockerHub(image)) {
        const found = (await dockerHubTags(image, tag)).find((t) => t.name === tag);
        return found?.platforms ?? [];
    }
    const [host, ...path] = image.split('/');
    const response = await fetch(`https://${host}/v2/${path.join('/')}/manifests/${tag}`, {
        headers: { Accept: 'application/vnd.oci.image.index.v1+json, application/vnd.docker.distribution.manifest.list.v2+json' },
    });
    if (response.status !== 200) {
        throw new UpstreamError(`${image}:${tag} manifest: HTTP ${response.status}`);
    }
    const manifest = (await response.json()) as any;
    if (!Array.isArray(manifest?.manifests)) {
        return [];
    }
    return manifest.manifests
        .filter((m: any) => m.platform?.os && m.platform.os !== 'unknown')
        .map((m: any) => platformOf(m.platform.os, m.platform.architecture, m.platform.variant));
}

export interface Resolved {
    base: string;
    relaxed: boolean;
    // Platforms the build needs that the tag doesn't publish
    missing: string[];
}

export async function resolveBase(templateBase: string, oldKey: string, newKey: string, platforms: string[]): Promise<Resolved | null> {
    const template = templateOf(templateBase, oldKey);
    if (!template) {
        return null;
    }
    const tags = isDockerHub(template.image) ? await dockerHubTags(template.image, newKey) : await registryV2Tags(template.image);
    const pick = pickTag(
        tags.map((t) => t.name),
        template,
        newKey,
    );
    if (!pick) {
        return null;
    }
    const published = tags.find((t) => t.name === pick.tag)?.platforms ?? (await registryPlatforms(template.image, pick.tag));
    return {
        base: `${template.image}:${pick.tag}`,
        relaxed: pick.relaxed,
        missing: platforms.filter((p) => !published.includes(p)),
    };
}
