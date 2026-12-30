// Line-based edits to ci/runtimes.toml. There is no TOML writer that keeps
// comments and layout, so edits touch only the lines they change and rely on
// every [<runtime>.build.versions] entry being a one-line inline table.

import type { BuildVersion } from '../types';

export type Eol = string | false;

const escape = (value: string) => value.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

function sectionBounds(lines: string[], header: string): [number, number] {
    const start = lines.findIndex((line) => line.trim() === `[${header}]`);
    if (start === -1) {
        throw new Error(`runtimes.toml: section [${header}] not found`);
    }
    let end = start + 1;
    while (end < lines.length && !/^\s*\[/.test(lines[end])) {
        end++;
    }
    return [start, end];
}

function entryLine(lines: string[], runtime: string, version: string): number {
    const [start, end] = sectionBounds(lines, `${runtime}.build.versions`);
    const pattern = new RegExp(`^"${escape(version)}"\\s*=\\s*\\{.*\\}\\s*$`);
    for (let i = start + 1; i < end; i++) {
        if (pattern.test(lines[i])) {
            return i;
        }
    }
    throw new Error(`runtimes.toml: one-line entry "${version}" not found in [${runtime}.build.versions]`);
}

export function formatEol(eol: Eol): string {
    return eol === false ? 'false' : `"${eol}"`;
}

export function setEol(text: string, runtime: string, version: string, eol: Eol): string {
    const lines = text.split('\n');
    const index = entryLine(lines, runtime, version);
    const line = lines[index];
    const value = `eol = ${formatEol(eol)}`;
    if (/\beol\s*=\s*("[^"]*"|false|true)/.test(line)) {
        lines[index] = line.replace(/\beol\s*=\s*("[^"]*"|false|true)/, value);
    } else {
        lines[index] = line.replace(/\s*\}\s*$/, `, ${value} }`);
    }
    return lines.join('\n');
}

function inline(value: unknown): string {
    if (typeof value === 'string') {
        return JSON.stringify(value);
    }
    if (typeof value === 'boolean') {
        return String(value);
    }
    if (Array.isArray(value)) {
        return `[${value.map(inline).join(', ')}]`;
    }
    const entries = Object.entries(value as Record<string, unknown>);
    return `{ ${entries.map(([k, v]) => `${/^[A-Za-z0-9_-]+$/.test(k) ? k : JSON.stringify(k)} = ${inline(v)}`).join(', ')} }`;
}

export function formatEntry(version: string, entry: BuildVersion & { eol: Eol }): string {
    const ordered: Record<string, unknown> = { base: entry.base };
    for (const key of ['build_base', 'version_dir', 'args', 'platforms'] as const) {
        if (entry[key] !== undefined) {
            ordered[key] = entry[key];
        }
    }
    ordered.eol = entry.eol;
    return `"${version}" = ${inline(ordered)}`;
}

// Adds a version as the newest one: first in the runtime's test `versions`
// array and first entry of its build table.
export function addVersion(text: string, runtime: string, version: string, entry: BuildVersion & { eol: Eol }): string {
    const lines = text.split('\n');

    const [start, end] = sectionBounds(lines, runtime);
    const at = lines.slice(start + 1, end).findIndex((line) => /^versions\s*=\s*\[/.test(line));
    if (at === -1) {
        throw new Error(`runtimes.toml: [${runtime}] has no versions array`);
    }
    const arrayLine = start + 1 + at;
    if (/\]\s*$/.test(lines[arrayLine])) {
        lines[arrayLine] = lines[arrayLine].replace(/\[\s*/, `["${version}", `);
    } else {
        const indent = lines[arrayLine + 1].match(/^\s*/)?.[0] ?? '    ';
        lines.splice(arrayLine + 1, 0, `${indent}"${version}",`);
    }

    const [buildStart, buildEnd] = sectionBounds(lines, `${runtime}.build.versions`);
    let first = buildStart + 1;
    while (first < buildEnd && !/^"/.test(lines[first])) {
        first++;
    }
    lines.splice(first, 0, formatEntry(version, entry));
    return lines.join('\n');
}
