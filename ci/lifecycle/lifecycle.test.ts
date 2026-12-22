import { describe, expect, test } from 'bun:test';
import { candidates, earliest, eolFor, eolRows, proposedBy, statusOf, type Upstream } from './plan';
import { policies, type Policy } from './policy';
import { pickTag, templateOf } from './registry';
import { addVersion, setEol } from './toml';
import { parseBunReleases, parseEndoflife, parseFlutter, parseSwift, type Cycle } from './upstream';

const cycle = (name: string, released: string, eol: string | false, extra: Partial<Cycle> = {}): Cycle => ({
    name,
    released,
    eol,
    isEol: false,
    lts: false,
    latest: `${name}.0`,
    ...extra,
});

describe('endoflife.date', () => {
    const release = { name: '3.15', releaseDate: '2026-10-09', isLts: false, isEol: false, eolFrom: '2031-10-31', latest: { name: '3.15.3' } };

    test('parses releases', () => {
        expect(parseEndoflife('python', { result: { releases: [release, { ...release, name: '3.16', eolFrom: null }] } })).toEqual([
            { name: '3.15', released: '2026-10-09', eol: '2031-10-31', isEol: false, lts: false, latest: '3.15.3' },
            { name: '3.16', released: '2026-10-09', eol: false, isEol: false, lts: false, latest: '3.15.3' },
        ]);
    });

    test('rejects an unexpected schema', () => {
        expect(() => parseEndoflife('python', { releases: [] })).toThrow('unexpected schema');
        expect(() => parseEndoflife('python', { result: { releases: [] } })).toThrow('empty');
        expect(() => parseEndoflife('python', { result: { releases: [{ ...release, eolFrom: '31/10/2031' }] } })).toThrow('eolFrom');
        expect(() => parseEndoflife('python', { result: { releases: [{ ...release, isEol: 'no' }] } })).toThrow('isEol');
    });
});

describe('release lists', () => {
    test('flutter groups stable releases into lines', () => {
        const lines = parseFlutter({
            releases: [
                { channel: 'stable', version: '3.50.4', release_date: '2026-12-21T22:22:01Z' },
                { channel: 'beta', version: '3.52.0-0.1.pre', release_date: '2026-12-20T00:00:00Z' },
                { channel: 'stable', version: '3.50.0', release_date: '2026-11-11T00:00:00Z' },
                { channel: 'stable', version: '3.47.9', release_date: '2026-10-01T00:00:00Z' },
            ],
        });
        expect(lines.map((l) => [l.name, l.released, l.latest, l.eol])).toEqual([
            ['3.50', '2026-11-11', '3.50.4', false],
            ['3.47', '2026-10-01', '3.47.9', false],
        ]);
    });

    test('swift accepts X.Y names', () => {
        expect(parseSwift([{ name: '5.8', date: '2023-03-30' }, { name: '5.8.1', date: '2023-06-01' }])[0]).toMatchObject({ name: '5.8', latest: '5.8.1', released: '2023-03-30' });
        expect(() => parseSwift({})).toThrow('unexpected schema');
    });

    test('bun skips drafts, prereleases and canary tags', () => {
        expect(
            parseBunReleases([
                { tag_name: 'bun-v1.5.0', draft: false, prerelease: false, published_at: '2026-12-18T22:02:22Z' },
                { tag_name: 'bun-v1.6.0', draft: false, prerelease: true, published_at: '2026-12-19T00:00:00Z' },
                { tag_name: 'canary', draft: false, prerelease: false, published_at: '2026-12-19T00:00:00Z' },
            ]),
        ).toEqual([{ version: '1.5.0', date: '2026-12-18' }]);
    });
});

describe('base tags', () => {
    const pick = (base: string, oldKey: string, newKey: string, tags: string[]) => pickTag(tags, templateOf(base, oldKey)!, newKey);

    test('re-pins the newest base to the new line', () => {
        expect(pick('node:26.15.1-alpine3.24', '26', '28', ['28.0.0-alpine3.24', '28.1.0-alpine3.24', '28.1.0-alpine3.23', '28.1.0', '280.0.0-alpine3.24'])).toEqual({ tag: '28.1.0-alpine3.24', relaxed: false });
        expect(pick('denoland/deno:alpine-2.9.8', '2.9', '2.10', ['alpine-2.10.0', 'alpine-2.10.1', 'alpine-2.1.0', 'alpine-2.10.1-rc1'])).toEqual({ tag: 'alpine-2.10.1', relaxed: false });
        expect(pick('eclipse-temurin:27.0.1.1_4-jdk-alpine-3.24', '27', '28', ['28_36-jdk-alpine-3.24', '28.0.1_9-jdk-alpine-3.24', '28-ea-jdk-alpine'])).toEqual({ tag: '28.0.1_9-jdk-alpine-3.24', relaxed: false });
        expect(pick('dart:3.13.7', '3.13', '3.14', ['3.14', '3.14.4', '3.14.5-sdk', '3.14.0-1.0.dev'])).toEqual({ tag: '3.14.4', relaxed: false });
        expect(pick('mcr.microsoft.com/dotnet/sdk:11.0.101-alpine3.24', '11', '12', ['12.0.100-preview.1-alpine3.24', '12.0.100-alpine3.24', '12.0.100-alpine3.24-arm64v8'])).toEqual({ tag: '12.0.100-alpine3.24', relaxed: false });
    });

    test('moves to the newest distro release only when the current one has no tag', () => {
        expect(pick('python:3.15.2-alpine3.24', '3.15', '3.16', ['3.16.0-alpine3.25', '3.16.0-alpine3.26', '3.16.0-bookworm'])).toEqual({ tag: '3.16.0-alpine3.26', relaxed: true });
        expect(pick('swift:6.2.4-jammy', '6.2', '6.4', ['6.4.4-noble'])).toBeNull();
    });

    test('finds the version inside the tag', () => {
        expect(templateOf('php:8.4.29-cli-alpine3.24', '8.4')).toEqual({ image: 'php', prefix: '', suffix: '-cli-alpine3.24' });
        expect(templateOf('debian:12.15-slim', '3.47')).toBeNull();
    });
});

describe('runtimes.toml edits', () => {
    const toml = [
        '[php]',
        'versions = ["8.4", "8.3"]',
        '',
        '[dart]',
        'versions = [',
        '    "3.13",',
        '    "3.12",',
        ']',
        '',
        '[php.build.versions]',
        '# comment about every line',
        '"8.4" = { base = "php:8.4.29-cli-alpine3.24", args = { PHP_SWOOLE_VERSION = "v6.1.10" } }',
        '"8.3" = { base = "php:8.3.38-cli-alpine3.24", eol = "2027-12-31" }',
        '',
        '[dart.build.versions]',
        '"3.13" = { base = "dart:3.13.7", eol = false }',
        '"3.12" = { base = "dart:3.12.2" }',
    ].join('\n');

    test('sets eol, inserting or replacing', () => {
        const next = setEol(setEol(toml, 'php', '8.4', '2028-12-31'), 'php', '8.3', false);
        expect(next).toContain('"8.4" = { base = "php:8.4.29-cli-alpine3.24", args = { PHP_SWOOLE_VERSION = "v6.1.10" }, eol = "2028-12-31" }');
        expect(next).toContain('"8.3" = { base = "php:8.3.38-cli-alpine3.24", eol = false }');
        expect(() => setEol(toml, 'php', '7.4', false)).toThrow('not found');
        expect(Bun.TOML.parse(next)).toBeTruthy();
    });

    test('adds a version first in both lists', () => {
        const next = addVersion(addVersion(toml, 'php', '8.5', { base: 'php:8.5.14-cli-alpine3.24', args: { PHP_SWOOLE_VERSION: 'v6.2.0' }, eol: '2029-12-31' }), 'dart', '3.14', {
            base: 'dart:3.14.4',
            eol: false,
        });
        const data = Bun.TOML.parse(next) as any;
        expect(data.php.versions).toEqual(['8.5', '8.4', '8.3']);
        expect(data.dart.versions).toEqual(['3.14', '3.13', '3.12']);
        expect(Object.keys(data.php.build.versions)).toEqual(['8.5', '8.4', '8.3']);
        expect(data.dart.build.versions['3.14']).toEqual({ base: 'dart:3.14.4', eol: false });
        expect(next).toContain('# comment about every line\n"8.5" = { base = "php:8.5.14-cli-alpine3.24", args = { PHP_SWOOLE_VERSION = "v6.2.0" }, eol = "2029-12-31" }');
    });
});

describe('plan', () => {
    const upstream: Upstream = {
        cycles: {
            node: [cycle('28', '2027-04-20', false), cycle('27', '2026-04-21', '2029-04-30', { lts: true }), cycle('26', '2025-05-05', '2029-04-30', { lts: true })],
            rust: [cycle('1.102', '2027-01-15', false), cycle('1.101', '2026-12-24', false), cycle('1.100', '2026-11-12', false), cycle('1.99', '2026-10-01', '2026-11-12')],
            php: [cycle('8.6', '2026-11-19', '2030-12-31'), cycle('8.5', '2025-11-20', '2029-12-31'), cycle('8.4', '2024-11-21', '2028-12-31')],
            kotlin: [cycle('2.5', '2026-12-02', '2028-06-02'), cycle('2.0', '2024-05-21', '2024-11-27')],
        },
        jdk: [cycle('25', '2025-09-22', '2033-09-30'), cycle('22', '2024-03-20', '2024-09-17')],
    };
    const data = {
        node: { build: { versions: { '26': { base: 'node:26.15.1-alpine3.24' } } } },
        rust: { build: { versions: { '1.99': { base: 'rust:1.99.1-alpine3.24' } } } },
        php: { build: { versions: { '8.4': { base: 'php:8.4.29-cli-alpine3.24' } } } },
        kotlin: {
            build: {
                versions: {
                    '2.5': { base: 'eclipse-temurin:25.0.5_8-jdk-alpine-3.23' },
                    '2.0': { base: 'eclipse-temurin:22.0.2_9-jdk-alpine' },
                },
            },
        },
    };
    const subset: Record<string, Policy> = { node: policies.node, rust: policies.rust, php: policies.php, kotlin: policies.kotlin };

    test('proposes released lines newer than the newest in the toml, by track', () => {
        const found = candidates(data, subset, upstream, '2026-12-30').map((c) => `${c.runtime}-${c.key}`);
        // node: 28 isn't released yet and not LTS; rust: only the newest released minor
        expect(found).toEqual(['node-27', 'rust-1.101', 'php-8.5', 'php-8.6']);
    });

    test('kotlin takes the earlier of its own and its JDK EOL', () => {
        expect(eolFor('kotlin', '2.0', data.kotlin.build.versions['2.0'].base, policies.kotlin, upstream)).toBe('2024-09-17');
        expect(eolFor('kotlin', '2.5', data.kotlin.build.versions['2.5'].base, policies.kotlin, upstream)).toBe('2028-06-02');
        expect(earliest(false, '2027-01-01')).toBe('2027-01-01');
        expect(earliest(false, false)).toBe(false);
    });

    test('a build version upstream does not list fails instead of getting no EOL', () => {
        const missing = { php: { build: { versions: { '7.4': { base: 'php:7.4.33-cli-alpine3.16' } } } } };
        expect(() => eolRows(missing, subset, upstream)).toThrow('no cycle "7.4"');
        const dateless = { ...upstream, cycles: { ...upstream.cycles, php: [cycle('7.4', '2019-11-28', false, { isEol: true })] } };
        expect(() => eolRows(missing, subset, dateless)).toThrow('without a date');
    });

    test('status', () => {
        expect(statusOf('2026-12-22', '2026-12-22')).toBe('past');
        expect(statusOf('2027-03-01', '2026-12-22')).toBe('near');
        expect(statusOf('2028-01-01', '2026-12-22')).toBe('supported');
        expect(statusOf(false, '2026-12-22')).toBe('none');
    });

    test('recognises a line already proposed by hand', () => {
        const prs = [
            { number: 626, title: 'feat: add dart 3.14 runtime', headRefName: 'feat/dart-3.14' },
            { number: 627, title: 'feat: add flutter 3.50 runtime', headRefName: 'feat/flutter-3.50' },
            { number: 700, title: 'feat(rust): add rust 1.100', headRefName: 'runtime-lifecycle/rust-1.100' },
        ];
        expect(proposedBy(prs, 'dart', '3.14', 'runtime-lifecycle/dart-3.14')).toBe(626);
        expect(proposedBy(prs, 'dart', '3.1', 'runtime-lifecycle/dart-3.1')).toBeNull();
        expect(proposedBy(prs, 'flutter', '3.5', 'runtime-lifecycle/flutter-3.5')).toBeNull();
        expect(proposedBy(prs, 'rust', '1.100', 'runtime-lifecycle/rust-1.100')).toBeNull();
    });
});
