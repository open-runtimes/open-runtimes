import { Logger } from "./logger.ts";
import { getContextBody } from "./getContextBody.ts";
import { config } from "./config.ts";

// The Fetch API Request constructor rejects these methods, so context.req.raw
// cannot be built for them.
const FORBIDDEN_REQUEST_METHODS = ["CONNECT", "TRACE", "TRACK"];

const USER_CODE_PATH = "/usr/local/server/src/function";

// User functions may return a native (Fetch API) Response instead of a
// context.res.* result. Converts it into the internal
// { stream, statusCode, headers } shape so the rest of the pipeline (reserved
// header filtering, charset defaults, logging headers) applies to it as well.
// Its body goes through the same streaming path as context.res.sendStream().
const fromNativeResponse = (response: Response) =>
  response.body === null
    ? { body: "", statusCode: response.status, headers: response.headers }
    : {
      stream: response.body,
      statusCode: response.status,
      headers: response.headers,
    };

export const action = async (logger: Logger, ctx: any) => {
  const timeout = ctx.request.headers.get(`x-open-runtimes-timeout`) ?? "";
  let safeTimeout: number | null = null;
  if (timeout) {
    if (isNaN(+timeout) || timeout === "0") {
      ctx.response.status = 500;
      ctx.response.body =
        'Header "x-open-runtimes-timeout" must be an integer greater than 0.';
      return;
    }

    safeTimeout = +timeout;
  }

  if (
    config.secret &&
    (ctx.request.headers.get("x-open-runtimes-secret") ?? "") !==
      config.secret
  ) {
    ctx.response.status = 500;
    ctx.response.body =
      'Unauthorized. Provide correct "x-open-runtimes-secret" header.';
    return;
  }

  const maxSize = 20 * 1024 * 1024;

  const contentLength = ctx.request.headers.get("content-length") ?? "0";
  if (+contentLength > maxSize) {
    throw new Error("Request body size exceeds the size limit.");
  }

  const contentType = (ctx.request.headers.get("content-type") ?? "text/plain")
    .toLowerCase();

  const bodyBinary: any = await getContextBody(ctx);

  if (bodyBinary.byteLength > maxSize) {
    throw new Error("Request body size exceeds the size limit.");
  }

  const headers: any = {};
  Array.from(ctx.request.headers.keys()).filter((header: any) =>
    !header.toLowerCase().startsWith("x-open-runtimes-")
  ).forEach((header: any) => {
    headers[header.toLowerCase()] = ctx.request.headers.get(header);
  });

  for (const header in config.headers) {
    headers[header.toLowerCase()] = `${config.headers[header]}`;
  }

  const scheme = ctx.request.headers.get("x-forwarded-proto") ?? "http";
  const defaultPort = scheme === "https" ? "443" : "80";
  const hostHeader = ctx.request.headers.get("host") ?? "";
  const host = hostHeader.includes(":") ? hostHeader.split(":")[0] : hostHeader;
  const port =
    +(hostHeader.includes(":") ? hostHeader.split(":")[1] : defaultPort);
  const path = ctx.request.url.pathname;
  const queryString = ctx.request.url.href.includes("?")
    ? ctx.request.url.href.split("?")[1]
    : "";
  const query: any = {};
  for (const param of queryString.split("&")) {
    let [key, ...valueArr] = param.split("=");
    const value = valueArr.join("=");

    if (key) {
      query[key] = value;
    }
  }

  const url = `${scheme}://${host}${
    port.toString() === defaultPort ? "" : `:${port}`
  }${path}${queryString === "" ? "" : `?${queryString}`}`;

  // Lazily built native (Fetch API) Request, see context.req.raw
  let rawRequest: Request | null = null;

  const context: any = {
    req: {
      get body() {
        if (contentType.startsWith("application/json")) {
          return this.bodyBinary && this.bodyBinary.byteLength > 0
            ? this.bodyJson
            : {};
        }

        return this.bodyText;
      },
      get bodyRaw() {
        return this.bodyText;
      },
      get bodyText() {
        const decoder = new TextDecoder();
        return decoder.decode(this.bodyBinary);
      },
      get bodyJson() {
        return JSON.parse(this.bodyText);
      },
      get bodyBinary() {
        return bodyBinary;
      },
      get raw() {
        if (FORBIDDEN_REQUEST_METHODS.includes(this.method.toUpperCase())) {
          throw new Error(
            `context.req.raw is not available for ${this.method} requests, because the Fetch API Request class does not allow this method.`,
          );
        }
        if (rawRequest === null) {
          rawRequest = new Request(this.url, {
            method: this.method,
            headers: this.headers,
            // GET and HEAD requests must not carry a body
            body: ["GET", "HEAD"].includes(this.method)
              ? undefined
              : this.bodyBinary,
          });
        }
        return rawRequest;
      },
      headers,
      method: ctx.request.method,
      url,
      query,
      queryString,
      host,
      port,
      scheme,
      path,
    },
    res: {
      send: function (body: any, statusCode = 200, headers: any = {}) {
        return {
          body: body,
          statusCode: statusCode,
          headers: headers,
        };
      },
      text: function (body: string, statusCode = 200, headers = {}) {
        const encoder = new TextEncoder();
        return this.binary(encoder.encode(body), statusCode, headers);
      },
      binary: function (bytes: any, statusCode = 200, headers = {}) {
        return {
          body: bytes,
          statusCode: statusCode,
          headers: headers,
        };
      },
      json: function (obj: any, statusCode = 200, headers: any = {}) {
        headers["content-type"] = "application/json";
        return this.text(JSON.stringify(obj), statusCode, headers);
      },
      empty: function () {
        return this.text("", 204, {});
      },
      redirect: function (url: string, statusCode = 301, headers: any = {}) {
        headers["location"] = url;
        return this.text("", statusCode, headers);
      },
      sendStream: function (source: any, statusCode = 200, headers: any = {}) {
        return {
          stream: source,
          statusCode: statusCode,
          headers: headers,
        };
      },
    },
    log: function (...messages: any) {
      logger.write(messages, Logger.TYPE_LOG);
    },
    error: function (...messages: any) {
      logger.write(messages, Logger.TYPE_ERROR);
    },
  };

  logger.overrideNativeLogs();

  let output: any = null;
  let userFunction: any = null;
  let deadline: number | null = null;
  let first: any = null;

  const entrypoint = config.entrypoint;
  const entrypointFilePath = USER_CODE_PATH + "/" + entrypoint;

  // Guard: Check file exists
  let fileExists = false;
  try {
    const stat = await Deno.stat(entrypointFilePath);
    fileExists = stat.isFile;
  } catch {
    fileExists = false;
  }

  if (!fileExists) {
    context.error(
      `Failed to load entrypoint, file ${entrypoint} does not exist.`,
    );
    logger.revertNativeLogs();
    output = context.res.text("", 503, {});
  }

  // Guard: Try to load module
  if (output === null) {
    try {
      userFunction = (await import(entrypointFilePath)).default;

      if (typeof userFunction !== "function") {
        throw new TypeError(
          "Function signature invalid. Did you forget to export a 'main' function?",
        );
      }
    } catch (e: any) {
      const message = e instanceof Error ? e.message : String(e);
      if (e instanceof SyntaxError) {
        context.error(`Syntax error in ${entrypoint}: ${message}`);
      } else if (e instanceof TypeError) {
        context.error(message);
      } else {
        context.error(`Failed to load module: ${message}`);
      }
      logger.revertNativeLogs();
      output = context.res.text("", 503, {});
    }
  }

  // Execute user function
  if (output === null) {
    async function execute() {
      output = await userFunction(context);
      if (output instanceof Response) {
        output = fromNativeResponse(output);
      }
      if (output?.stream !== undefined && output.statusCode !== 204) {
        // Pulled before the status is sent, so a source that fails or stalls
        // before its first chunk answers like a failed main function.
        output.stream = output.stream[Symbol.asyncIterator]();
        first = await output.stream.next();
      }
    }

    try {
      if (safeTimeout !== null) {
        const safeTimeoutConst: number = safeTimeout;
        let executed = true;
        deadline = Date.now() + safeTimeoutConst * 1000;

        // Until it fires, a pending timer holds this execution in memory, so
        // clear it as soon as the race is settled.
        let timer: ReturnType<typeof setTimeout> | undefined;
        const timeoutPromise = new Promise((promiseRes) => {
          timer = setTimeout(() => {
            executed = false;
            promiseRes(true);
          }, safeTimeoutConst * 1000);
        });

        try {
          await Promise.race([execute(), timeoutPromise]);
        } finally {
          clearTimeout(timer);
        }

        if (!executed) {
          context.error("Execution timed out.");
          output = context.res.text("", 500, {});
        }
      } else {
        await execute();
      }
    } catch (e: any) {
      context.error(e.stack || e);
      output = context.res.text("", 500, {});
    } finally {
      logger.revertNativeLogs();
    }
  }

  if (output === null || output === undefined) {
    context.error(
      "Return statement missing. return context.res.empty() if no response is expected.",
    );
    output = context.res.text("", 500, {});
  }

  output.body = output.body ?? "";
  output.statusCode = output.statusCode ?? 200;
  output.headers = output.headers ?? {};

  if (output.headers instanceof Headers) {
    for (const [header, value] of output.headers) {
      if (header.toLowerCase().startsWith("x-open-runtimes-")) {
        continue;
      }

      ctx.response.headers.append(header.toLowerCase(), value);
    }
  } else {
    for (const header in output.headers) {
      if (header.toLowerCase().startsWith("x-open-runtimes-")) {
        continue;
      }

      ctx.response.headers.set(header.toLowerCase(), output.headers[header]);
    }
  }

  const contentTypeValue =
    (ctx.response.headers.get("content-type") ?? "text/plain").toLowerCase();
  if (
    !contentTypeValue.startsWith("multipart/") &&
    !contentTypeValue.includes("charset=")
  ) {
    ctx.response.headers.set(
      "content-type",
      contentTypeValue + "; charset=utf-8",
    );
  }

  ctx.response.headers.set("x-open-runtimes-log-id", logger.id);

  if (output.stream !== undefined && output.statusCode !== 204) {
    ctx.response.headers.delete("content-length");

    const iterator = output.stream;
    let timer: ReturnType<typeof setTimeout> | undefined;
    let timeOut: (() => Promise<void>) | undefined;

    logger.overrideNativeLogs();

    const finish = async () => {
      clearTimeout(timer);
      logger.revertNativeLogs();
      await logger.end();
    };

    const body = new ReadableStream({
      start(controller) {
        // The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
        if (deadline === null) {
          return;
        }

        timeOut = async () => {
          context.error("Execution timed out.");
          Promise.resolve(iterator.return?.()).catch(() => {});
          await finish().catch(() => {});
          controller.error(new Error("Execution timed out."));
        };
        timer = setTimeout(timeOut, safeTimeout! * 1000);
      },
      async pull(controller) {
        let next;
        try {
          next = first ?? (await iterator.next());
          first = null;
        } catch (e: any) {
          context.error(e.stack || e);
          await finish();
          controller.error(e);
          return;
        }

        if (next.done) {
          await finish();
          controller.close();
          return;
        }

        controller.enqueue(
          typeof next.value === "string"
            ? new TextEncoder().encode(next.value)
            : next.value,
        );
        // Sending nothing must not reset the timeout
        if (timeOut !== undefined && next.value.length > 0) {
          clearTimeout(timer);
          timer = setTimeout(timeOut, safeTimeout! * 1000);
        }
      },
      cancel() {
        Promise.resolve(iterator.return?.()).catch(() => {});
        return finish();
      },
    });

    ctx.response.status = output.statusCode;
    ctx.response.body = body;
    return;
  }

  await logger.end();

  ctx.response.status = output.statusCode;
  if (output.statusCode !== 204) {
    ctx.response.body = output.body;
  }
};
