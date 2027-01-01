import { fileStreamReady } from "./fileStreamReady.ts";
import { JSONParse } from "./jsonParser.ts";
import { config } from "./config.ts";

// Loggers that have the console overridden, oldest first
const overriding: Logger[] = [];

export class Logger {
  static TYPE_ERROR = "error";
  static TYPE_LOG = "log";

  writePromises: Promise<any>[] = [];

  id = "";
  enabled = false;
  includesNativeInfo = false;

  streamLogs: Deno.FsFile | null = null;
  streamErrors: Deno.FsFile | null = null;
  nativeLogsCache: { [key: string]: any } = {};

  constructor(status: string | null = null, id: string | null = null) {
    this.enabled = (status ? status : "enabled") === "enabled";

    if (this.enabled) {
      this.id = id
        ? id
        : (config.env === "development" ? "dev" : this.generateId());
    }
  }

  async setup() {
    if (this.enabled && config.logsDirectory) {
      const [streamLogs, streamErrors] = await Promise.all([
        Deno.open(`${config.logsDirectory}/${this.id}_logs.log`, {
          create: true,
          append: true,
        }),
        Deno.open(`${config.logsDirectory}/${this.id}_errors.log`, {
          create: true,
          append: true,
        }),
      ]);

      await Promise.all([
        fileStreamReady(streamLogs),
        fileStreamReady(streamErrors),
      ]);

      this.streamLogs = streamLogs;
      this.streamErrors = streamErrors;
    }
  }

  write(messages: any[], type = Logger.TYPE_LOG, native = false) {
    if (!this.enabled) {
      return;
    }

    if (native && !this.includesNativeInfo) {
      this.includesNativeInfo = true;
      this.write([
        "Native logs detected. Use context.log() or context.error() for better experience.",
      ]);
    }

    const stream = type === Logger.TYPE_ERROR
      ? this.streamErrors
      : this.streamLogs;

    let stringLog = messages
      .map((message) => {
        if (message instanceof Error) {
          return message.stack || String(message);
        }
        if (typeof message === "string") {
          return message;
        }
        try {
          return JSONParse(message);
        } catch {
          return String(message);
        }
      })
      .join(" ");

    if (stringLog.length > 8000) {
      stringLog = stringLog.substring(0, 8000);
      stringLog += "... Log truncated due to size limit (8000 characters)";
    }

    const encoded = new TextEncoder().encode(stringLog + "\n");
    // Each sink is guarded on its own so one failing never drops the other
    try {
      (type === Logger.TYPE_ERROR ? Deno.stderr : Deno.stdout).writeSync(
        encoded,
      );
    } catch (error) {
      // Silently fail to prevent 500 errors in runtime
      // Log write failures should not crash the runtime
    }

    try {
      if (stream) {
        this.writePromises.push(stream.write(encoded));
      }
    } catch (error) {
      // Silently fail to prevent 500 errors in runtime
    }
  }

  async end() {
    if (!this.enabled) {
      return;
    }

    // Covers an execution that failed before it reverted
    this.revertNativeLogs();
    this.enabled = false;

    for (const promise of this.writePromises) {
      await promise;
    }

    this.streamLogs?.close();
    this.streamErrors?.close();
  }

  overrideNativeLogs() {
    if (!this.enabled) {
      return;
    }

    const { log, error, info, debug, warn } = console;
    this.nativeLogsCache = { log, error, info, debug, warn };
    overriding.push(this);

    console.log =
      console.info =
      console.debug =
      console.warn =
      console.error =
        (...args: any[]) => {
          this.write(args, Logger.TYPE_LOG, true);
        };
  }

  revertNativeLogs() {
    const index = overriding.indexOf(this);
    if (index === -1) {
      return;
    }

    overriding.splice(index, 1);
    const newer = overriding[index];
    if (newer) {
      // The newer execution keeps the console and restores it for both
      newer.nativeLogsCache = this.nativeLogsCache;
    } else {
      Object.assign(console, this.nativeLogsCache);
    }
  }

  // Recreated from https://www.php.net/manual/en/function.uniqid.php
  generateId(padding = 7) {
    const now = new Date();
    const sec = Math.floor(now.getTime() / 1000);
    const msec = now.getMilliseconds();
    const baseId = sec.toString(16) + msec.toString(16).padStart(5, "0");
    let randomPadding = "";
    for (let i = 0; i < padding; i++) {
      const randomHexDigit = Math.floor(Math.random() * 16).toString(16);
      randomPadding += randomHexDigit;
    }
    return baseId + randomPadding;
  }
}
