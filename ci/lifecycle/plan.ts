// Compares ci/runtimes.toml with the upstream lines: the EOL each build
// version should carry, the versions past or near EOL, and new lines.

import type { BuildConfig } from '../types';
import { jdkOf, type Policy } from './policy';
import { compareVersions, type Cycle } from './upstream';
import type { Eol } from './toml';

export const NEAR_EOL_DAYS = 90;

export interface Upstream {
    cycles: Record<string, Cycle[]>;
    // eclipse-temurin cycles, for Kotlin's base JDK
    jdk: Cycle[];
}

export interface EolRow {
    runtime: string;
    version: string;
    current: Eol | undefined;
    eol: Eol;
}

function findCycle(cycles: Cycle[], name: string, what: string): Cycle {
    const cycle = cycles.find((c) => c.name === name);
    if (!cycle) {
        // A line we build that upstream doesn't list is a source change, not a
        // version without EOL
        throw new Error(`${what}: upstream has no cycle "${name}"`);
    }
    if (cycle.isEol && cycle.eol === false) {
        throw new Error(`${what}: upstream marks cycle "${name}" EOL without a date`);
    }
    return cycle;
}

export function earliest(a: Eol, b: Eol): Eol {
    if (a === false) {
        return b;
    }
    if (b === false) {
        return a;
    }
    return a < b ? a : b;
}

export function eolFor(runtime: string, version: string, base: string, policy: Policy, upstream: Upstream): Eol {
    if (policy.eol === 'none') {
        return false;
    }
    const cycleName = policy.cycle ? policy.cycle(version) : version;
    const own = findCycle(upstream.cycles[runtime] ?? [], cycleName, `${runtime} ${version}`).eol;
    if (policy.eol === 'upstream') {
        return own;
    }
    const jdk = jdkOf(base);
    if (!jdk) {
        throw new Error(`${runtime} ${version}: cannot tell the JDK of base "${base}"`);
    }
    return earliest(own, findCycle(upstream.jdk, jdk, `${runtime} ${version} JDK`).eol);
}

export function eolRows(data: Record<string, any>, policies: Record<string, Policy>, upstream: Upstream): EolRow[] {
    const rows: EolRow[] = [];
    for (const [runtime, config] of Object.entries<any>(data)) {
        const build: BuildConfig | undefined = config.build;
        if (!build) {
            continue;
        }
        const policy = policies[runtime];
        if (!policy) {
            throw new Error(`${runtime}: no lifecycle policy in ci/lifecycle/policy.ts`);
        }
        for (const [version, entry] of Object.entries(build.versions)) {
            rows.push({ runtime, version, current: entry.eol, eol: eolFor(runtime, version, entry.base, policy, upstream) });
        }
    }
    return rows;
}

export function daysUntil(eol: string, today: string): number {
    return Math.round((Date.parse(eol) - Date.parse(today)) / 86_400_000);
}

export type Status = 'past' | 'near' | 'supported' | 'none';

export function statusOf(eol: Eol, today: string): Status {
    if (eol === false) {
        return 'none';
    }
    const days = daysUntil(eol, today);
    return days <= 0 ? 'past' : days <= NEAR_EOL_DAYS ? 'near' : 'supported';
}

export interface Candidate {
    runtime: string;
    cycle: Cycle;
    // The toml key the new line gets
    key: string;
    // The newest existing entry, the template for base, args and overlays
    from: string;
}

export function newestKey(versions: string[]): string {
    return [...versions].sort((a, b) => compareVersions(b, a))[0];
}

export function candidates(data: Record<string, any>, policies: Record<string, Policy>, upstream: Upstream, today: string): Candidate[] {
    const found: Candidate[] = [];
    for (const [runtime, policy] of Object.entries(policies)) {
        if (policy.track === 'none') {
            continue;
        }
        const versions = Object.keys(data[runtime]?.build?.versions ?? {});
        if (versions.length === 0) {
            continue;
        }
        const from = newestKey(versions);
        const newestCycle = policy.cycle ? policy.cycle(from) : from;
        const fresh = (upstream.cycles[runtime] ?? [])
            .filter((c) => compareVersions(c.name, newestCycle) > 0)
            .filter((c) => c.released !== null && c.released <= today)
            .filter((c) => policy.track !== 'lts' || c.lts)
            .sort((a, b) => compareVersions(a.name, b.name));
        const chosen = policy.track === 'latest' ? fresh.slice(-1) : fresh;
        for (const cycle of chosen) {
            found.push({ runtime, cycle, key: cycle.name, from });
        }
    }
    return found;
}

// An open pull request that already adds the line, by title or branch:
// "feat: add dart 3.14 runtime", "feat/flutter-3.50"
export function proposedBy(prs: { number: number; title: string; headRefName: string }[], runtime: string, key: string, ownBranch: string): number | null {
    const escape = (value: string) => value.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    const name = new RegExp(`(^|[^a-z0-9])${escape(runtime)}(?![a-z0-9])`, 'i');
    const line = new RegExp(`(^|[^0-9.])${escape(key)}(?![0-9]|\\.[0-9])`);
    const mentions = (text: string) => name.test(text) && line.test(text);
    const match = prs.find((pr) => pr.headRefName !== ownBranch && (mentions(pr.title) || mentions(pr.headRefName)));
    return match?.number ?? null;
}
