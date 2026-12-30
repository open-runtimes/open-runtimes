export interface BuildVersion {
    base: string;
    build_base?: string;
    args?: Record<string, string>;
    platforms?: string[];
    version_dir?: string;
    // Upstream end-of-life date (YYYY-MM-DD), or false when upstream publishes
    // none. Kept in sync by `bun ci/lifecycle.ts eol`.
    eol?: string | false;
}

export interface BuildConfig {
    image?: string;
    runtime_dir?: string;
    platforms?: string[];
    versions: Record<string, BuildVersion>;
}
