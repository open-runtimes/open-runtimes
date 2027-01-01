const fs = require("fs");
const config = require("./config");

// Loaded lazily so the ESM loader spin-up stays off the server boot path.
// On Node with require(esm) support the first structured log loads it
// synchronously, so no log is ever serialized without it, and Logger.ready
// resolves immediately. Older Nodes cannot load an ESM-only package
// synchronously, so there Logger.ready is the import itself and the server
// keeps gating listen on it, exactly as before this optimization.
let _superjson;
const superjson = () => {
  if (!_superjson) {
    const module = require("superjson");
    _superjson = module.default ?? module;
  }
  return _superjson;
};

let _ready;
if (process.features.require_module) {
  _ready = Promise.resolve();
} else {
  _ready = import("superjson").then((m) => {
    _superjson = m.default;
  });
}

// Loggers that have the console overridden, oldest first
const overriding = [];

class Logger {
  static TYPE_ERROR = "error";
  static TYPE_LOG = "log";

  id = "";
  enabled = false;
  includesNativeInfo = false;

  streamLogs = null;
  streamErrors = null;
  nativeLogsCache = {};

  constructor(status, id) {
    this.enabled = (status ? status : "enabled") === "enabled";

    if (this.enabled) {
      this.id = id
        ? id
        : config.env === "development"
          ? "dev"
          : this.generateId();
      if (config.logsDirectory) {
        this.streamLogs = fs.createWriteStream(
          `${config.logsDirectory}/${this.id}_logs.log`,
          {
            flags: "a",
          },
        );
        this.streamErrors = fs.createWriteStream(
          `${config.logsDirectory}/${this.id}_errors.log`,
          {
            flags: "a",
          },
        );
      }
    }
  }

  write(messages, type = Logger.TYPE_LOG, native = false) {
    if (!this.enabled) {
      return;
    }

    if (native && !this.includesNativeInfo) {
      this.includesNativeInfo = true;
      this.write([
        "Native logs detected. Use context.log() or context.error() for better experience.",
      ]);
    }

    const stream =
      type === Logger.TYPE_ERROR ? this.streamErrors : this.streamLogs;

    let stringLog = messages
      .map((message) => {
        if (message instanceof Error) {
          return message.stack || String(message);
        }
        if (typeof message === "string") {
          return message;
        }
        try {
          const serializer = superjson();
          return serializer
            ? JSON.stringify(serializer.serialize(message).json)
            : JSON.stringify(message);
        } catch {
          return String(message);
        }
      })
      .join(" ");

    if (stringLog.length > 8000) {
      stringLog = stringLog.substring(0, 8000);
      stringLog += "... Log truncated due to size limit (8000 characters)";
    }

    // Each sink is guarded on its own so one failing never drops the other
    try {
      (type === Logger.TYPE_ERROR ? process.stderr : process.stdout).write(
        stringLog + "\n",
      );
    } catch (err) {
      // Silently ignore write failures to prevent runtime crashes
      // The logging system should not cause the main execution to fail
    }

    try {
      stream?.write(stringLog + "\n");
    } catch (err) {
      // Silently ignore write failures to prevent runtime crashes
    }
  }

  async end() {
    if (!this.enabled) {
      return;
    }

    // Covers an execution that failed before it reverted
    this.revertNativeLogs();
    this.enabled = false;

    await Promise.all(
      [this.streamLogs, this.streamErrors].filter(Boolean).map(
        (stream) =>
          new Promise((res) => {
            stream.on("close", res);
            stream.end();
          }),
      ),
    );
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
        (...args) => {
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

Logger.ready = _ready;
module.exports = Logger;
