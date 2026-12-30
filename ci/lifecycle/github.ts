// git and gh plumbing for the pull requests and the EOL issue.

export const LABEL = 'runtime-lifecycle';
export const BOT_NAME = 'github-actions[bot]';
export const BOT_EMAIL = '41898282+github-actions[bot]@users.noreply.github.com';

export function run(cmd: string[], options: { cwd: string; token?: string; allowFailure?: boolean; input?: string }): string {
    const env = { ...process.env };
    if (options.token) {
        env.GH_TOKEN = options.token;
    }
    const result = Bun.spawnSync(cmd, { cwd: options.cwd, env, stdin: options.input ? Buffer.from(options.input) : undefined, stdout: 'pipe', stderr: 'pipe' });
    if (result.exitCode !== 0 && !options.allowFailure) {
        throw new Error(`${cmd.slice(0, 3).join(' ')} failed (${result.exitCode}): ${result.stderr.toString().trim()}`);
    }
    return result.exitCode === 0 ? result.stdout.toString() : '';
}

export function succeeds(cmd: string[], cwd: string, token?: string): boolean {
    const env = token ? { ...process.env, GH_TOKEN: token } : process.env;
    return Bun.spawnSync(cmd, { cwd, env, stdout: 'ignore', stderr: 'ignore' }).exitCode === 0;
}

export interface PullRequest {
    number: number;
    title: string;
    headRefName: string;
    state: string;
    isDraft: boolean;
    url: string;
}

export function openPullRequests(cwd: string, token?: string): PullRequest[] {
    return JSON.parse(run(['gh', 'pr', 'list', '--state', 'open', '--limit', '300', '--json', 'number,title,headRefName,state,isDraft,url'], { cwd, token }));
}

function pullRequestFor(cwd: string, branch: string, token: string): PullRequest | null {
    const prs: PullRequest[] = JSON.parse(run(['gh', 'pr', 'list', '--head', branch, '--state', 'all', '--limit', '1', '--json', 'number,title,headRefName,state,isDraft,url'], { cwd, token }));
    return prs[0] ?? null;
}

export type Outcome = { action: 'opened' | 'updated' | 'unchanged' | 'declined' | 'hands-off'; url?: string };

// Commits the working tree (checked out from origin/main) to `branch` and
// opens or updates its pull request. A closed PR means the change was
// declined; a branch with commits by anyone but the bot is left alone.
export function upsertPullRequest(
    cwd: string,
    token: string,
    branch: string,
    commitMessage: string,
    fingerprint: string,
    pr: { title: string; body: string; draft: boolean },
    dispatchTests = false,
): Outcome {
    const existing = pullRequestFor(cwd, branch, token);
    if (existing && existing.state === 'CLOSED') {
        return { action: 'declined', url: existing.url };
    }
    if (existing && existing.state === 'MERGED') {
        return { action: 'unchanged', url: existing.url };
    }

    const remote = run(['git', 'ls-remote', '--heads', 'origin', branch], { cwd }).trim() !== '';
    if (remote) {
        run(['git', 'fetch', '--quiet', 'origin', `+refs/heads/${branch}:refs/remotes/origin/${branch}`], { cwd });
        const authors = run(['git', 'log', '--format=%ae', `origin/main..origin/${branch}`], { cwd }).split('\n').filter(Boolean);
        if (authors.some((author) => author !== BOT_EMAIL)) {
            return { action: 'hands-off', url: existing?.url };
        }
    }

    // Re-push only when the proposal itself changed or the PR conflicts with
    // main: every push to a runtimes.toml PR re-runs the whole test matrix.
    const trailer = `Lifecycle-Fingerprint: ${fingerprint}`;
    const conflicting = existing !== null && run(['gh', 'pr', 'view', String(existing.number), '--json', 'mergeable', '--jq', '.mergeable'], { cwd, token }).trim() === 'CONFLICTING';
    const same = remote && !conflicting && run(['git', 'log', '-1', '--format=%B', `origin/${branch}`], { cwd }).includes(trailer);
    if (!same) {
        run(['git', 'add', '-A'], { cwd });
        run(['git', '-c', `user.name=${BOT_NAME}`, '-c', `user.email=${BOT_EMAIL}`, 'commit', '--quiet', '-m', `${commitMessage}\n\n${trailer}`], { cwd });
        run(['git', 'push', '--quiet', '--force', 'origin', `HEAD:refs/heads/${branch}`], { cwd });
    }
    const changed = !same;

    if (!existing) {
        const args = ['gh', 'pr', 'create', '--base', 'main', '--head', branch, '--title', pr.title, '--body-file', '-', '--label', LABEL];
        if (pr.draft) {
            args.push('--draft');
        }
        const url = run(args, { cwd, token, input: pr.body }).trim();
        if (dispatchTests) {
            startTests(cwd, token, branch);
        }
        return { action: 'opened', url };
    }
    if (changed && dispatchTests) {
        startTests(cwd, token, branch);
    } else if (dispatchTests && approveHeldRuns(cwd, token, run(['git', 'rev-parse', `origin/${branch}`], { cwd }).trim(), 1) === 'approved') {
        // A run left on hold by an earlier sync that failed after its push.
        console.log(`Approved a held test run left on ${branch}.`);
    }

    run(['gh', 'pr', 'edit', String(existing.number), '--title', pr.title, '--body-file', '-'], { cwd, token, input: pr.body });
    if (existing.isDraft !== pr.draft) {
        run(['gh', 'pr', 'ready', String(existing.number), ...(pr.draft ? ['--undo'] : [])], { cwd, token });
    }
    return { action: changed ? 'updated' : 'unchanged', url: existing.url };
}

// A pull request opened or pushed with GITHUB_TOKEN gets a pull_request run
// held for approval ("action_required"). Approving it runs the tests as part of
// the pull request, where reviewers see the checks.
function approveHeldRuns(cwd: string, token: string, sha: string, attempts: number): 'approved' | 'none' | 'refused' {
    for (let attempt = 0; attempt < attempts; attempt++) {
        if (attempt > 0) {
            Bun.sleepSync(5000);
        }
        const held: number[] = JSON.parse(
            run(['gh', 'api', `repos/{owner}/{repo}/actions/runs?event=pull_request&head_sha=${sha}`, '--jq', '[.workflow_runs[] | select(.conclusion == "action_required") | .id]'], { cwd, token }) || '[]',
        );
        if (held.length > 0) {
            return held.every((id) => succeeds(['gh', 'api', '--method', 'POST', `repos/{owner}/{repo}/actions/runs/${id}/approve`], cwd, token)) ? 'approved' : 'refused';
        }
    }
    return 'none';
}

// After a push: approve the held run, or, when none shows up or approving is
// refused, dispatch the tests on the branch. Those checks land on the commit
// but aren't linked to the pull request.
function startTests(cwd: string, token: string, branch: string): void {
    const result = approveHeldRuns(cwd, token, run(['git', 'rev-parse', 'HEAD'], { cwd }).trim(), 12);
    if (result === 'approved') {
        console.log(`Approved the held test run for ${branch}.`);
        return;
    }
    console.log(`${result === 'refused' ? 'Approving the held test run was refused' : 'No held test run'} for ${branch}; dispatching the test workflow on the branch.`);
    run(['gh', 'workflow', 'run', 'test.yaml', '--ref', branch], { cwd, token });
}

export function ensureLabel(cwd: string, token: string): void {
    run(['gh', 'label', 'create', LABEL, '--color', 'f02e65', '--description', 'Opened by the runtime lifecycle workflow', '--force'], { cwd, token });
}

interface Issue {
    number: number;
    body: string;
    url: string;
}

// One rolling issue, found by its marker among open issues with the label.
// The body is rewritten only when it changes; versions that newly crossed
// into a state get a comment, which is what notifies watchers.
export function upsertIssue(cwd: string, token: string, marker: string, title: string, body: string, comment: string | null): Outcome {
    const issues: Issue[] = JSON.parse(run(['gh', 'issue', 'list', '--label', LABEL, '--state', 'open', '--limit', '100', '--json', 'number,body,url'], { cwd, token }));
    const existing = issues.find((issue) => issue.body.includes(marker));
    if (!existing) {
        const url = run(['gh', 'issue', 'create', '--title', title, '--label', LABEL, '--body-file', '-'], { cwd, token, input: body }).trim();
        return { action: 'opened', url };
    }
    if (existing.body.trim() === body.trim()) {
        return { action: 'unchanged', url: existing.url };
    }
    run(['gh', 'issue', 'edit', String(existing.number), '--body-file', '-'], { cwd, token, input: body });
    if (comment) {
        run(['gh', 'issue', 'comment', String(existing.number), '--body-file', '-'], { cwd, token, input: comment });
    }
    return { action: 'updated', url: existing.url };
}

export function previousIssueBody(cwd: string, token: string, marker: string): string | null {
    const issues: Issue[] = JSON.parse(run(['gh', 'issue', 'list', '--label', LABEL, '--state', 'open', '--limit', '100', '--json', 'number,body,url'], { cwd, token }));
    return issues.find((issue) => issue.body.includes(marker))?.body ?? null;
}
