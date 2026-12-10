import Foundation
import Vapor

var env = try Environment.detect()
try LoggingSystem.bootstrap(from: &env)
let app = Application(env)
defer { app.shutdown() }

app.on(.GET, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.GET, "**", body: .collect(maxSize: "20mb"), use: execute)
app.on(.POST, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.POST, "**", body: .collect(maxSize: "20mb"), use: execute)
app.on(.PATCH, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.PATCH, "**", body: .collect(maxSize: "20mb"), use: execute)
app.on(.PUT, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.PUT, "**", body: .collect(maxSize: "20mb"), use: execute)
app.on(.DELETE, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.DELETE, "**", body: .collect(maxSize: "20mb"), use: execute)
app.on(.OPTIONS, "", body: .collect(maxSize: "20mb"), use: execute)
app.on(.OPTIONS, "**", body: .collect(maxSize: "20mb"), use: execute)

func execute(req: Request) async throws -> Response {
    if req.uri.path == "/__opr/health" {
        return Response(
            status: .ok,
            body: .init(string: "OK")
        )
    }

    if req.uri.path == "/__opr/timings" {
        let timings = try String(contentsOfFile: "/mnt/telemetry/timings.txt", encoding: .utf8)
        var outputHeaders = HTTPHeaders()
        outputHeaders.add(name: "content-type", value: "text/plain; charset=utf-8")
        return Response(
            status: .ok,
            headers: outputHeaders,
            body: .init(string: timings)
        )
    }

    let headerLogger = req.headers["x-open-runtimes-logging"]
    var loggerStatus = ""
    if !headerLogger.isEmpty {
        loggerStatus = headerLogger.first ?? ""
    }

    let headerLogId = req.headers["x-open-runtimes-log-id"]
    var logId = ""
    if !headerLogId.isEmpty {
        logId = headerLogId.first ?? ""
    }

    let logger = RuntimeLogger(status: loggerStatus, id: logId)
    do {
        return try await action(logger: logger, req: req)
    } catch {
        logger.write(message: error, type: RuntimeLogger.TYPE_ERROR)
        logger.end()

        var outputHeaders = HTTPHeaders()
        outputHeaders.add(name: "x-open-runtimes-log-id", value: logger.id)

        let code: HTTPResponseStatus = .custom(code: UInt(500), reasonPhrase: "")
        let resBody: Response.Body = .init(string: "")

        return Response(
            status: code,
            headers: outputHeaders,
            body: resBody
        )
    }
}

/// Vapor's body writer is not Sendable; it is only used on its own event loop.
struct StreamWriter: @unchecked Sendable {
    let writer: BodyStreamWriter
}

func action(logger: RuntimeLogger, req: Request) async throws -> Response {
    var safeTimeout = -1
    let timeout = req.headers["x-open-runtimes-timeout"]
    if !timeout.isEmpty {
        let timeoutInt = Int(timeout.first!) ?? 0
        if timeoutInt == 0 {
            return Response(
                status: .internalServerError,
                body: .init(
                    string: "Header \"x-open-runtimes-timeout\" must be an integer greater than 0."
                )
            )
        }

        safeTimeout = timeoutInt
    }

    if OprConfig.secret != "" {
        if !req.headers.contains(name: "x-open-runtimes-secret")
            || req.headers["x-open-runtimes-secret"].first != OprConfig.secret
        {
            return Response(
                status: .internalServerError,
                body: .init(
                    string: "Unauthorized. Provide correct \"x-open-runtimes-secret\" header."
                )
            )
        }
    }

    var headers = [String: String]()
    let method = req.method.string
    let scheme = req.uri.scheme!
    let host = req.uri.host!
    let port = req.uri.port!
    let path = req.uri.path
    let queryString = req.uri.query
    var query = [String: String]()

    if let queryString {
        for param in queryString.split(separator: "&") {
            let parts = param.split(separator: "=", maxSplits: 1)

            var key: String? = nil
            var value: String? = nil

            if parts.isEmpty {
                continue
            }
            if parts.count >= 1 {
                key = String(parts[0])
            }
            if parts.count == 2 {
                value = String(parts[1])
            }

            query[key!] = value ?? ""
        }
    }

    var url = "\(scheme)://\(host)"

    if (scheme == "http" && port != 80) || (scheme == "https" && port != 443) {
        url += ":\(port)"
    }

    url += path

    if !((queryString ?? "").isEmpty) {
        url += "?"
        url += queryString!
    }

    for header in req.headers {
        let key = header.name.lowercased()
        if !key.starts(with: "x-open-runtimes-") {
            headers[key] = header.value
        }
    }

    for (key, value) in OprConfig.headers {
        headers[key] = value
    }

    var bodyBinary = Data()
    if let requestBodyData = req.body.data {
        bodyBinary = Data(buffer: requestBodyData)
    }

    let request = RuntimeRequest(
        bodyBinary: bodyBinary,
        headers: headers,
        method: method,
        url: url,
        scheme: scheme,
        host: host,
        port: port,
        path: path,
        queryString: queryString,
        query: query,
        raw: req
    )

    let response = RuntimeResponse()

    let context = RuntimeContext(
        request: request,
        response: response,
        logger: logger
    )

    var output: RuntimeOutput
    var first: Data?
    let deadline = safeTimeout > 0 ? Date(timeIntervalSinceNow: Double(safeTimeout)) : nil

    do {
        if let deadline {
            do {
                (output, first) = try await withThrowingTaskGroup(of: (RuntimeOutput, Data?).self) { group in
                    group.addTask {
                        // swiftformat:disable:next hoistAwait, hoistTry
                        let output = try await annotateError(try await main(context: context))
                        // Pull the first chunk before the status is sent, so a stream failing at once still answers 500
                        // swiftformat:disable:next hoistAwait, hoistTry
                        let first = try await annotateError(try await output.stream?())
                        return (output, first)
                    }
                    group.addTask {
                        let interval = deadline.timeIntervalSinceNow
                        try await Task.sleep(nanoseconds: UInt64(interval * 1_000_000_000))
                        try Task.checkCancellation()
                        throw CancellationError()
                    }

                    let result = try await group.next()!

                    group.cancelAll()

                    return result
                }
            } catch {
                context.error("Execution timed out.")
                output = context.res.text("", statusCode: 500)
            }
        } else {
            // swiftformat:disable:next hoistAwait, hoistTry
            output = try await annotateError(try await main(context: context))
            // swiftformat:disable:next hoistAwait, hoistTry
            first = try await annotateError(try await output.stream?())
        }
    } catch {
        context.error(error)
        output = context.res.text("", statusCode: 500)
    }

    var outputHeaders = HTTPHeaders()
    for header in output.headers {
        let key = header.key.lowercased()
        if !key.starts(with: "x-open-runtimes-") {
            outputHeaders.add(name: key, value: header.value)
        }
    }

    let contentTypeValue = (outputHeaders.first(name: "content-type") ?? "text/plain").lowercased()
    if !contentTypeValue.starts(with: "multipart/"), !contentTypeValue.contains("charset=") {
        outputHeaders.replaceOrAdd(
            name: "content-type", value: contentTypeValue + "; charset=utf-8"
        )
    }

    outputHeaders.add(name: "x-open-runtimes-log-id", value: logger.id)

    if let stream = output.stream {
        return Response(
            status: .custom(code: UInt(output.statusCode), reasonPhrase: ""),
            headers: outputHeaders,
            body: .init(stream: { [first, safeTimeout] writer in
                let streamWriter = StreamWriter(writer: writer)
                let write: @Sendable (Data) async -> Bool = { data in
                    // NIO encodes an empty chunk as the terminating chunk
                    guard !data.isEmpty else {
                        return true
                    }
                    do {
                        try await streamWriter.writer.eventLoop.flatSubmit {
                            streamWriter.writer.write(.buffer(ByteBuffer(bytes: data)))
                        }.get()
                        return true
                    } catch {
                        return false
                    }
                }

                Task {
                    do {
                        // The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
                        var timedOut = false
                        var chunk = first
                        var silence = DispatchTime.now().uptimeNanoseconds + UInt64(max(safeTimeout, 0)) * 1_000_000_000
                        while let data = chunk {
                            // Sending nothing must not reset the timeout
                            if !data.isEmpty {
                                guard await write(data) else {
                                    break
                                }
                                // A write that outlasted the silence must not earn a fresh one
                                if safeTimeout > 0, DispatchTime.now().uptimeNanoseconds >= silence {
                                    timedOut = true
                                    break
                                }
                                silence = DispatchTime.now().uptimeNanoseconds + UInt64(max(safeTimeout, 0)) * 1_000_000_000
                            }
                            guard safeTimeout > 0 else {
                                // swiftformat:disable:next hoistAwait, hoistTry
                                chunk = try await annotateError(try await stream())
                                continue
                            }
                            let now = DispatchTime.now().uptimeNanoseconds
                            let wait = silence > now ? silence - now : 0
                            let next = try await withThrowingTaskGroup(of: Data??.self) { group in
                                group.addTask {
                                    // swiftformat:disable:next hoistAwait, hoistTry
                                    .some(try await annotateError(try await stream()))
                                }
                                group.addTask {
                                    try await Task.sleep(nanoseconds: wait)
                                    return .none
                                }

                                let next = try await group.next()!

                                group.cancelAll()

                                return next
                            }
                            guard let next else {
                                timedOut = true
                                break
                            }
                            chunk = next
                        }
                        if timedOut {
                            context.error("Execution timed out.")
                        }
                    } catch {
                        context.error(error)
                    }

                    context.logger.end()
                    streamWriter.writer.eventLoop.execute {
                        streamWriter.writer.write(.end, promise: nil)
                    }
                }
            })
        )
    }

    logger.end()

    let code: HTTPResponseStatus = .custom(code: UInt(output.statusCode), reasonPhrase: "")
    let resBody: Response.Body = .init(data: output.body)

    return Response(
        status: code,
        headers: outputHeaders,
        body: resBody
    )
}

print("HTTP server successfully started!")

try app.run()
