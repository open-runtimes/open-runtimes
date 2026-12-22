// Runtime lifecycle: new upstream release lines and end-of-life dates.
//
//   bun ci/lifecycle.ts check           offline: every build version records a valid `eol`
//   bun ci/lifecycle.ts report          fetch upstream, print the report; writes nothing
//   bun ci/lifecycle.ts eol             write upstream EOL dates into ci/runtimes.toml
//   bun ci/lifecycle.ts sync            report, then update the EOL issue and open or
//                                       update pull requests (CI only, see below)
//
// Options: --max-prs <n> (sync, default 5), --today <YYYY-MM-DD>.
//
// `sync` runs in .github/workflows/runtime-lifecycle.yml. It updates the EOL
// issue with GH_TOKEN, and opens pull requests only when PR_TOKEN is set. PR_TOKEN
// is a GitHub App token, or GITHUB_TOKEN with DISPATCH_TESTS=true: pushes by
// GITHUB_TOKEN start no pull_request run, so each pushed branch gets a
// workflow_dispatch of the test workflow instead.
//
// Every fetch fails the run on a non-200 response or an unexpected schema,
// before anything is written; so does a build version upstream doesn't list.

import { appendFileSync, readFileSync, writeFileSync } from 'fs';
import { createHash } from 'crypto';
import { dirname, join } from 'path';
import type { BuildConfig } from './types';
import { ensureLabel, openPullRequests, previousIssueBody, run, upsertIssue, upsertPullRequest, type Outcome, type PullRequest } from './lifecycle/github';
import { candidates, daysUntil, eolRows, newestKey, proposedBy, statusOf, type Candidate, type EolRow, type Upstream } from './lifecycle/plan';

function relative(days: number): string {
    return days < 0 ? `${-days} days ago` : days === 0 ? 'today' : `in ${days} days`;
}
import { policies } from './lifecycle/policy';
import { apply, body, branchFor, prepare, title, type Proposal } from './lifecycle/propose';
import { formatEol, setEol, type Eol } from './lifecycle/toml';
import { compareVersions, fetchEndoflife, type Cycle } from './lifecycle/upstream';

const repoRoot = join(dirname(Bun.main), '..');
const tomlPath = join(repoRoot, 'ci/runtimes.toml');
const EOL_BRANCH = 'runtime-lifecycle/eol-dates';
const ISSUE_MARKER = '<!-- runtime-lifecycle:eol-report -->';

const argv = process.argv.slice(2);
const command = argv[0] ?? 'report';
const option = (name: string) => {
    const index = argv.indexOf(`--${name}`);
    return index === -1 ? undefined : argv[index + 1];
};
const today = option('today') ?? new Date().toISOString().slice(0, 10);
const maxPrs = Number(option('max-prs') ?? 5);

function loadToml(): { text: string; data: Record<string, any> } {
    const text = readFileSync(tomlPath, 'utf-8');
    return { text, data: Bun.TOML.parse(text) as Record<string, any> };
}

function check(): void {
    const { data } = loadToml();
    const errors: string[] = [];
    const counts = { past: 0, near: 0, supported: 0, none: 0 };
    for (const [runtime, config] of Object.entries<any>(data)) {
        const build: BuildConfig | undefined = config.build;
        if (!build) {
            continue;
        }
        if (!policies[runtime]) {
            errors.push(`${runtime}: no lifecycle policy in ci/lifecycle/policy.ts`);
        }
        for (const [version, entry] of Object.entries(build.versions)) {
            const eol = entry.eol;
            const valid = eol === false || (typeof eol === 'string' && /^\d{4}-\d{2}-\d{2}$/.test(eol) && !Number.isNaN(Date.parse(eol)));
            if (!valid) {
                errors.push(`${runtime} ${version}: eol must be "YYYY-MM-DD" or false (got ${JSON.stringify(eol)}); run: bun ci/lifecycle.ts eol`);
                continue;
            }
            counts[statusOf(eol, today)]++;
        }
    }
    if (errors.length > 0) {
        console.error('runtimes.toml lifecycle fields are invalid:');
        errors.forEach((error) => console.error(`  - ${error}`));
        process.exit(1);
    }
    console.log(`eol recorded for every build version: ${counts.past} past EOL, ${counts.near} within 90 days, ${counts.supported} supported, ${counts.none} without an upstream EOL.`);
}

async function fetchUpstream(data: Record<string, any>): Promise<Upstream> {
    const runtimes = Object.keys(policies).filter((runtime) => data[runtime]?.build);
    const [jdk, ...results] = await Promise.all([fetchEndoflife('eclipse-temurin'), ...runtimes.map((runtime) => policies[runtime].fetch())]);
    const cycles: Record<string, Cycle[]> = {};
    runtimes.forEach((runtime, index) => (cycles[runtime] = results[index]));
    return { cycles, jdk };
}

interface Plan {
    rows: EolRow[];
    changes: EolRow[];
    proposals: Proposal[];
    // Lines already proposed by someone else's open PR
    elsewhere: { candidate: Candidate; pr: number }[];
}

async function plan(data: Record<string, any>, upstream: Upstream, prs: PullRequest[] | null): Promise<Plan> {
    const rows = eolRows(data, policies, upstream);
    const changes = rows.filter((row) => row.current !== row.eol);
    const proposals: Proposal[] = [];
    const elsewhere: Plan['elsewhere'] = [];
    for (const candidate of candidates(data, policies, upstream, today)) {
        const pr = prs ? proposedBy(prs, candidate.runtime, candidate.key, branchFor(candidate.runtime, candidate.key)) : null;
        if (pr !== null) {
            elsewhere.push({ candidate, pr });
            continue;
        }
        proposals.push(await prepare(repoRoot, data, candidate, policies[candidate.runtime], upstream));
    }
    return { rows, changes, proposals, elsewhere };
}

const show = (eol: Eol | undefined) => (eol === undefined ? '—' : eol === false ? 'none' : eol);

function report(data: Record<string, any>, upstream: Upstream, result: Plan, outcomes: Map<string, Outcome>): string {
    const out: string[] = [`## Runtime lifecycle (${today})`, ''];

    out.push('### New upstream lines', '');
    if (result.proposals.length === 0 && result.elsewhere.length === 0) {
        out.push('None.', '');
    } else {
        out.push('| Runtime | Line | Released | Upstream EOL | Base | State |', '|---|---|---|---|---|---|');
        result.proposals.forEach((p, index) => {
            const outcome = outcomes.get(p.branch);
            const would = p.todos.length > 0 ? `would open as draft: ${p.todos.length} TODO` : 'would open';
            const state = outcome ? `${outcome.action}${outcome.url ? ` ${outcome.url}` : ''}` : index >= maxPrs ? `${would}, after this run's cap of ${maxPrs}` : would;
            out.push(`| ${p.candidate.runtime} | ${p.candidate.key} | ${p.candidate.cycle.released} | ${show(p.entry.eol)} | \`${p.entry.base}\` | ${state} |`);
        });
        for (const { candidate, pr } of result.elsewhere) {
            out.push(`| ${candidate.runtime} | ${candidate.key} | ${candidate.cycle.released} | ${show(candidate.cycle.eol)} | | already proposed in #${pr} |`);
        }
        out.push('');
        for (const p of result.proposals.filter((p) => p.todos.length > 0)) {
            out.push(`<details><summary>${p.candidate.runtime} ${p.candidate.key}: TODO</summary>`, '', ...p.todos.map((t) => `- ${t}`), '', '</details>', '');
        }
    }

    out.push(`### EOL dates that differ from upstream (${result.changes.length})`, '');
    if (result.changes.length > 0) {
        out.push('| Runtime | Version | runtimes.toml | Upstream |', '|---|---|---|---|');
        result.changes.forEach((c) => out.push(`| ${c.runtime} | ${c.version} | ${show(c.current)} | ${show(c.eol)} |`));
        const outcome = outcomes.get(EOL_BRANCH);
        if (outcome) {
            out.push('', `Pull request: ${outcome.action}${outcome.url ? ` ${outcome.url}` : ''}`);
        }
        out.push('');
    }

    for (const [status, heading] of [
        ['past', 'Past EOL'],
        ['near', `EOL within 90 days`],
    ] as const) {
        const rows = result.rows.filter((row) => statusOf(row.eol, today) === status);
        out.push(`### ${heading} (${rows.length})`, '');
        if (rows.length > 0) {
            out.push('| Runtime | Version | EOL | When |', '|---|---|---|---|');
            rows.forEach((row) => out.push(`| ${row.runtime} | ${row.version} | ${row.eol} | ${relative(daysUntil(row.eol as string, today))} |`));
            out.push('');
        }
    }

    out.push('### Sources', '', '| Runtime | Source | Newest upstream line | Newest in runtimes.toml |', '|---|---|---|---|');
    for (const [runtime, policy] of Object.entries(policies)) {
        const versions = Object.keys(data[runtime]?.build?.versions ?? {});
        const newest = upstream.cycles[runtime]?.filter((c) => c.released !== null && c.released <= today).map((c) => c.name).sort((a, b) => compareVersions(b, a))[0];
        out.push(`| ${runtime} | ${policy.source} | ${newest ?? '—'} | ${versions.length > 0 ? newestKey(versions) : '—'} |`);
    }
    out.push('');
    return out.join('\n');
}

function summary(markdown: string): void {
    console.log(markdown);
    if (process.env.GITHUB_STEP_SUMMARY) {
        appendFileSync(process.env.GITHUB_STEP_SUMMARY, `${markdown}\n`);
    }
}

function writeEol(text: string, changes: EolRow[]): string {
    return changes.reduce((current, change) => setEol(current, change.runtime, change.version, change.eol), text);
}

function bake(): void {
    run(['bun', 'ci/bake.ts'], { cwd: repoRoot });
}

function fingerprint(...parts: (string | Buffer)[]): string {
    const hash = createHash('sha256');
    parts.forEach((part) => hash.update(part));
    return hash.digest('hex').slice(0, 16);
}

function resetToMain(): void {
    run(['git', 'checkout', '--quiet', '--force', '-B', 'runtime-lifecycle/work', 'origin/main'], { cwd: repoRoot });
    run(['git', 'clean', '--quiet', '-fd', '--', 'ci', 'runtimes', 'tests/resources', 'docker-bake.json'], { cwd: repoRoot });
}

function issueBody(rows: EolRow[]): { body: string; state: { past: string[]; near: string[] } } {
    const pick = (status: 'past' | 'near') => rows.filter((row) => statusOf(row.eol, today) === status);
    const past = pick('past');
    const near = pick('near');
    const state = { past: past.map((r) => `${r.runtime}-${r.version}`), near: near.map((r) => `${r.runtime}-${r.version}`) };
    const table = (list: EolRow[]) =>
        // No day counts: the body would change every day and be rewritten on every run.
        list.length === 0 ? ['None.'] : ['| Runtime | Version | EOL |', '|---|---|---|', ...list.map((r) => `| ${r.runtime} | ${r.version} | ${r.eol} |`)];
    const body = [
        ISSUE_MARKER,
        `<!-- runtime-lifecycle:state ${JSON.stringify(state)} -->`,
        'Build versions in `ci/runtimes.toml` whose upstream end-of-life date has passed or is within 90 days, from the `eol` field the [runtime lifecycle workflow](../blob/main/.github/workflows/runtime-lifecycle.yml) keeps in sync with upstream. Images keep being rebuilt after EOL; removing a version is a separate decision.',
        '',
        `## Past EOL (${past.length})`,
        '',
        ...table(past),
        '',
        `## EOL within 90 days (${near.length})`,
        '',
        ...table(near),
    ].join('\n');
    return { body, state };
}

async function main(): Promise<void> {
    if (command === 'check') {
        check();
        return;
    }
    if (!['report', 'eol', 'sync'].includes(command)) {
        console.error(`Unknown command "${command}". Use check, report, eol or sync.`);
        process.exit(2);
    }

    const { text, data } = loadToml();
    const upstream = await fetchUpstream(data);

    if (command === 'eol') {
        const changes = eolRows(data, policies, upstream).filter((row) => row.current !== row.eol);
        writeFileSync(tomlPath, writeEol(text, changes));
        changes.forEach((c) => console.log(`${c.runtime} ${c.version}: ${show(c.current)} -> ${formatEol(c.eol)}`));
        console.log(`${changes.length} eol value(s) written.`);
        return;
    }

    const issueToken = process.env.GH_TOKEN;
    const prToken = process.env.PR_TOKEN;
    const dispatchTests = process.env.DISPATCH_TESTS === 'true';
    let prs: PullRequest[] | null = null;
    try {
        prs = openPullRequests(repoRoot, issueToken);
    } catch (error) {
        if (command === 'sync') {
            throw error;
        }
        console.warn(`Not checking open pull requests: ${(error as Error).message}`);
    }

    const result = await plan(data, upstream, prs);
    const outcomes = new Map<string, Outcome>();

    if (command === 'sync') {
        if (!issueToken) {
            throw new Error('sync needs GH_TOKEN');
        }
        ensureLabel(repoRoot, issueToken);

        const { body: issue, state } = issueBody(result.rows);
        const previous = previousIssueBody(repoRoot, issueToken, ISSUE_MARKER);
        const before = JSON.parse(previous?.match(/runtime-lifecycle:state (.*?) -->/)?.[1] ?? '{"past":[],"near":[]}');
        const crossedPast = state.past.filter((id) => !before.past.includes(id));
        const crossedNear = state.near.filter((id) => !before.near.includes(id) && !before.past.includes(id));
        const comment =
            previous && (crossedPast.length > 0 || crossedNear.length > 0)
                ? [crossedPast.length > 0 ? `Reached EOL: ${crossedPast.join(', ')}` : '', crossedNear.length > 0 ? `EOL within 90 days: ${crossedNear.join(', ')}` : ''].filter(Boolean).join('\n\n')
                : null;
        outcomes.set('issue', upsertIssue(repoRoot, issueToken, ISSUE_MARKER, 'Runtime versions past or near end of life', issue, comment));

        if (prToken) {
            const start = run(['git', 'rev-parse', 'HEAD'], { cwd: repoRoot }).trim();
            run(['git', 'fetch', '--quiet', 'origin', 'main'], { cwd: repoRoot });
            try {
                if (result.changes.length > 0) {
                    resetToMain();
                    const updated = writeEol(readFileSync(tomlPath, 'utf-8'), result.changes);
                    writeFileSync(tomlPath, updated);
                    const lines = result.changes.map((c) => `| ${c.runtime} | ${c.version} | ${show(c.current)} | ${show(c.eol)} |`);
                    outcomes.set(
                        EOL_BRANCH,
                        upsertPullRequest(repoRoot, prToken, EOL_BRANCH, 'chore: update runtime EOL dates from upstream', fingerprint(JSON.stringify(result.changes)), {
                            title: 'chore: update runtime EOL dates from upstream',
                            body: [
                                '<!-- runtime-lifecycle:eol-dates -->',
                                'Upstream end-of-life dates changed for these build versions. Opened by the [runtime lifecycle workflow](../blob/main/.github/workflows/runtime-lifecycle.yml); it rewrites this branch from `main` while only it has committed here.',
                                '',
                                '| Runtime | Version | runtimes.toml | Upstream |',
                                '|---|---|---|---|',
                                ...lines,
                            ].join('\n'),
                            draft: false,
                        }, dispatchTests),
                    );
                }
                for (const proposal of result.proposals.slice(0, maxPrs)) {
                    resetToMain();
                    apply(repoRoot, proposal);
                    bake();
                    const { runtime, key } = proposal.candidate;
                    outcomes.set(
                        proposal.branch,
                        upsertPullRequest(repoRoot, prToken, proposal.branch, title(proposal), fingerprint(JSON.stringify(proposal.entry), ...proposal.files.flatMap((f) => [f.path, f.content])), {
                            title: title(proposal),
                            body: body(proposal, policies[runtime].source, `<!-- runtime-lifecycle:release:${runtime}-${key} -->`),
                            draft: proposal.todos.length > 0,
                        }, dispatchTests),
                    );
                }
            } finally {
                run(['git', 'checkout', '--quiet', '--force', start], { cwd: repoRoot, allowFailure: true });
            }
            if (result.proposals.length > maxPrs) {
                console.log(`${result.proposals.length - maxPrs} more new line(s) wait for the next run (--max-prs ${maxPrs}).`);
            }
        }
    }

    let markdown = report(data, upstream, result, outcomes);
    if (command === 'sync') {
        const issue = outcomes.get('issue');
        markdown += `\nEOL issue: ${issue?.action} ${issue?.url ?? ''}\n`;
        if (!prToken) {
            markdown += '\n**Report-only:** no `PR_TOKEN`, so no pull requests were opened.\n';
        }
    }
    summary(markdown);
}

try {
    await main();
} catch (error) {
    summary(`## Runtime lifecycle (${today})\n\n**Failed:** ${(error as Error).message}`);
    process.exit(1);
}
