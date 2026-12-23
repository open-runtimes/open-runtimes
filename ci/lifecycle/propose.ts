// Turns a new upstream line into the changes a manual add makes: the test
// `versions` entry, the build entry, and copies of the newest version's
// overlay directories.

import { existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'fs';
import { dirname, join, relative } from 'path';
import type { BuildVersion } from '../types';
import { eolFor, type Candidate, type Upstream } from './plan';
import type { Policy } from './policy';
import { resolveBase } from './registry';
import { addVersion, formatEntry, type Eol } from './toml';

const DEFAULT_PLATFORMS = ['linux/amd64', 'linux/arm64'];

export interface Proposal {
    candidate: Candidate;
    branch: string;
    entry: BuildVersion & { eol: Eol };
    files: { path: string; content: Buffer }[];
    // Reasons the proposal can't be merged as is; any makes the PR a draft
    todos: string[];
    notes: string[];
}

function walk(dir: string): string[] {
    return readdirSync(dir).flatMap((name) => {
        const path = join(dir, name);
        return statSync(path).isDirectory() ? walk(path) : [path];
    });
}

export function branchFor(runtime: string, key: string): string {
    return `runtime-lifecycle/${runtime}-${key}`;
}

export async function prepare(repoRoot: string, data: Record<string, any>, candidate: Candidate, policy: Policy, upstream: Upstream): Promise<Proposal> {
    const { runtime, key, from, cycle } = candidate;
    const build = data[runtime].build;
    const newest: BuildVersion = build.versions[from];
    const todos: string[] = [];
    const notes: string[] = [];
    const platforms = newest.platforms ?? build.platforms ?? DEFAULT_PLATFORMS;

    let base = newest.base;
    if (policy.base === 'copy') {
        notes.push(`Base \`${base}\` is copied from ${runtime} ${from}: it carries the toolchain, not the ${runtime} version.`);
    } else {
        const resolved = await resolveBase(newest.base, from, key, platforms);
        if (!resolved) {
            todos.push(`No tag for ${runtime} ${key} matches the pattern of \`${newest.base}\` (${runtime} ${from}). Set \`base\` by hand; it is a copy of ${from}'s for now.`);
        } else {
            base = resolved.base;
            if (resolved.relaxed) {
                notes.push(`\`${newest.base}\`'s distro release has no ${key} tag; picked the newest one, \`${base}\`.`);
            }
            if (resolved.missing.length > 0) {
                todos.push(`\`${base}\` doesn't publish ${resolved.missing.join(', ')}, which ${runtime} ${from} builds for. Pick another base or set \`platforms\`.`);
            }
        }
    }

    const args = { ...(newest.args ?? {}), ...(policy.lineArgs?.(cycle) ?? {}) };
    for (const arg of policy.reviewArgs ?? []) {
        if (arg in args) {
            todos.push(`\`${arg} = "${args[arg]}"\` is copied from ${runtime} ${from}; confirm it supports ${runtime} ${key}.`);
        }
    }
    todos.push(...(policy.reviewNotes?.(key) ?? []));

    const entry: BuildVersion & { eol: Eol } = { base, eol: eolFor(runtime, key, base, policy, upstream) };
    if (newest.build_base) {
        entry.build_base = newest.build_base;
        todos.push(`\`build_base\` is copied from ${runtime} ${from}; re-pin it to ${key}.`);
    }
    if (Object.keys(args).length > 0) {
        entry.args = args;
    }
    if (newest.platforms) {
        entry.platforms = newest.platforms;
    }

    const files: Proposal['files'] = [];
    const overlays = [
        [join('runtimes', build.runtime_dir ?? runtime, 'versions', from), join('runtimes', build.runtime_dir ?? runtime, 'versions', key)],
        [join('tests/resources/functions', runtime, from), join('tests/resources/functions', runtime, key)],
    ];
    for (const [source, target] of overlays) {
        if (!existsSync(join(repoRoot, source))) {
            continue;
        }
        if (existsSync(join(repoRoot, target))) {
            todos.push(`\`${target}\` already exists; check it matches ${key}.`);
            continue;
        }
        let rewritten = 0;
        for (const file of walk(join(repoRoot, source))) {
            const path = join(target, relative(join(repoRoot, source), file));
            let content = readFileSync(file);
            if (Array.isArray(policy.overlay)) {
                for (const rewrite of policy.overlay.filter((r) => r.files.test(file))) {
                    const text = content.toString('utf-8');
                    const next = text.replace(rewrite.from(from), () => {
                        rewritten++;
                        return rewrite.to(key);
                    });
                    content = Buffer.from(next, 'utf-8');
                }
            }
            files.push({ path, content });
        }
        if (policy.overlay === undefined) {
            todos.push(`\`${target}\` is a verbatim copy of \`${source}\`; update the version-specific values in it.`);
        } else if (Array.isArray(policy.overlay) && rewritten === 0) {
            todos.push(`\`${target}\` is a copy of \`${source}\` where no version reference was rewritten; check it.`);
        } else {
            notes.push(`\`${target}\` is copied from \`${source}\`${Array.isArray(policy.overlay) ? ` with ${rewritten} version reference(s) rewritten to ${key}` : ''}.`);
        }
    }

    return { candidate, branch: branchFor(runtime, key), entry, files, todos, notes };
}

export function apply(repoRoot: string, proposal: Proposal): void {
    const tomlPath = join(repoRoot, 'ci/runtimes.toml');
    const { runtime, key } = proposal.candidate;
    writeFileSync(tomlPath, addVersion(readFileSync(tomlPath, 'utf-8'), runtime, key, proposal.entry));
    for (const file of proposal.files) {
        mkdirSync(dirname(join(repoRoot, file.path)), { recursive: true });
        writeFileSync(join(repoRoot, file.path), file.content);
    }
}

export function title(proposal: Proposal): string {
    const { runtime, key } = proposal.candidate;
    return `feat(${runtime}): add ${runtime} ${key}`;
}

export function body(proposal: Proposal, source: string, marker: string): string {
    const { runtime, key, cycle, from } = proposal.candidate;
    const lines = [
        marker,
        `Upstream released ${runtime} ${key}; this adds it as \`openruntimes/${runtime}:v5-${key}\`. Opened by the [runtime lifecycle workflow](../blob/main/.github/workflows/runtime-lifecycle.yml) from public upstream data.`,
        '',
        '| | |',
        '|---|---|',
        `| Source | ${source} |`,
        `| Released | ${cycle.released ?? 'unknown'} |`,
        `| Newest release | ${cycle.latest} |`,
        `| Upstream EOL | ${proposal.entry.eol === false ? 'none published' : proposal.entry.eol} |`,
        `| Template | ${runtime} ${from} |`,
        '',
        '```toml',
        formatEntry(key, proposal.entry),
        '```',
        '',
    ];
    if (proposal.todos.length > 0) {
        lines.push('## TODO before this can merge', '', ...proposal.todos.map((t) => `- [ ] ${t}`), '');
    }
    if (proposal.notes.length > 0) {
        lines.push('## Notes', '', ...proposal.notes.map((n) => `- ${n}`), '');
    }
    lines.push(
        '## Review',
        '',
        `- [ ] CI builds and tests \`${runtime}-${key}\``,
        '- [ ] The formatter check passes on the newest version (it runs only there), or the sources are reformatted',
        '',
        'The workflow regenerates this branch from `main` on every run while only it has committed here. Push a commit of your own and it stops touching the branch; close the PR to decline the line.',
    );
    return lines.join('\n');
}
