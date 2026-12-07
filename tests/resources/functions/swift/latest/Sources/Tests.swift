import AsyncHTTPClient
import Crypto
import Foundation

func main(context: RuntimeContext) async throws -> RuntimeOutput {
    let action = context.req.headers["x-action"] ?? "default"

    switch action {
    case "plaintextResponse":
        return context.res.text("Hello World 👋")
    case "jsonResponse":
        return try context.res.json([
            "json": true,
            "message": "Developers are awesome.",
        ])
    case "customCharsetResponse":
        return context.res.text("ÅÆ", headers: [
            "content-type": "text/plain; charset=iso-8859-1",
        ])
    case "uppercaseCharsetResponse":
        return context.res.text("ÅÆ", headers: [
            "content-type": "TEXT/PLAIN",
        ])
    case "multipartResponse":
        return context.res.text("""
        --12345
        Content-Disposition: form-data; name=\"partOne\"

        Why just have one part?
        --12345
        Content-Disposition: form-data; name=\"partTwo\"

        When you can have two!
        --12345--
        """, headers: [
            "content-type": "multipart/form-data; boundary=12345",
        ])
    case "redirectResponse":
        return context.res.redirect("https://github.com/")
    case "emptyResponse":
        return context.res.empty()
    case "noResponse":
        _ = context.res.text("This should be ignored, as it is not returned.")

        // Simulate test data. Return necessary in Swift
        context.error("Return statement missing. return context.res.empty() if no response is expected.")

        return context.res.text("", statusCode: 500)
    case "doubleResponse":
        _ = context.res.text("This should be ignored.")
        return context.res.text("This should be returned.")
    case "enforcedHeaders":
        return try context.res.json([
            "x-custom": context.req.headers["x-custom"] ?? "",
            "x-custom-uppercase": context.req.headers["x-custom-uppercase"] ?? "",
            "x-open-runtimes-custom": context.req.headers["x-open-runtimes-custom"] ?? "",
        ])
    case "headersResponse":
        return context.res.text("OK", statusCode: 200, headers: [
            "first-header": "first-value",
            "second-header": context.req.headers["x-open-runtimes-custom-in-header"] ?? "missing",
            "cookie": context.req.headers["cookie"] ?? "missing",
            "x-open-runtimes-custom-out-header": "third-value",
        ])
    case "statusResponse":
        return context.res.text("FAIL", statusCode: 404)
    case "requestMethod":
        return context.res.text(context.req.method)
    case "requestUrl":
        return try context.res.json([
            "url": context.req.url,
            "scheme": context.req.scheme,
            "host": context.req.host,
            "port": context.req.port,
            "path": context.req.path,
            "queryString": context.req.queryString,
            "query": context.req.query,
        ])
    case "rawRequest":
        let raw = context.req.raw
        return try context.res.json([
            "method": raw.method.string,
            "path": raw.url.path,
            "bodyText": raw.body.string ?? "",
            "controlHeader": raw.headers.first(name: "x-open-runtimes-custom-header") ?? "",
        ])
    case "requestHeaders":
        return try context.res.json(context.req.headers)
    case "requestBodyText":
        return context.res.text(context.req.bodyText)
    case "requestBodyJson":
        // Throwing of invalid JSON caused crash instead of exception. We expect that test to throw here instead
        do {
            _ = try JSONSerialization.jsonObject(
                with: context.req.bodyText.data(using: .utf8)!,
                options: .allowFragments
            ) as! [String: Any?]

            return try context.res.json(context.req.bodyJson)
        } catch {
            throw annotatedError(NSError(domain: "Invalid JSON", code: 500))
        }
    case "requestBodyBinary":
        return context.res.binary(context.req.bodyBinary)
    case "requestBodyTextAuto":
        return context.res.text(context.req.body as! String)
    case "requestBodyJsonAuto":
        return try context.res.json(context.req.body as! [String: Any?])
    case "binaryResponse1":
        var bytes = Data()
        bytes.append(contentsOf: [0, 10, 255])
        return context.res.binary(bytes) // Data
    case "binaryResponse2":
        var bytes = Data()
        bytes.append(contentsOf: [0, 20, 255])
        return context.res.binary(bytes) // Just a filler
    case "binaryResponse3":
        var bytes = Data()
        bytes.append(contentsOf: [0, 30, 255])
        return context.res.binary(bytes) // Just a filler
    case "binaryResponse4":
        var bytes = Data()
        bytes.append(contentsOf: [0, 40, 255])
        return context.res.binary(bytes) // Just a filler
    case "binaryResponse5":
        var bytes = Data()
        bytes.append(contentsOf: [0, 50, 255])
        return context.res.binary(bytes) // Just a filler
    case "binaryResponseLarge":
        let bytes = context.req.bodyBinary
        let hex = Insecure.MD5.hash(data: bytes).map { String(format: "%02hhx", $0) }.joined()
        return context.res.text(hex, statusCode: 200, headers: [
            "x-method": context.req.method,
        ])
    case "streamResponse":
        let chunks = AsyncStream<String> { continuation in
            for chunk in ["first\n", "second\n", "third\n"] {
                continuation.yield(chunk)
            }
            continuation.finish()
        }.map { chunk in
            if chunk == "first\n" {
                context.log("Stream log.")
            } else {
                try await Task.sleep(nanoseconds: 1_000_000_000)
            }
            return chunk
        }
        return context.res.sendStream(chunks, statusCode: 201, headers: ["x-stream": "yes"])
    case "streamException":
        let chunks = AsyncThrowingStream<String, Error> { continuation in
            continuation.yield("first\n")
            continuation.finish(throwing: annotatedError(NSError(domain: "Stream failed", code: 500)))
        }
        return context.res.sendStream(chunks)
    case "streamTimeout":
        try await Task.sleep(nanoseconds: 1_000_000_000)
        let chunks = AsyncStream<String> { continuation in
            continuation.yield("first\n")
            continuation.yield("second\n")
            continuation.finish()
        }.map { chunk in
            if chunk == "second\n" {
                try await Task.sleep(nanoseconds: 5_000_000_000)
            }
            return chunk
        }
        return context.res.sendStream(chunks)
    case "streamActive":
        let chunks = AsyncStream<Int> { continuation in
            for index in 0 ... 8 {
                continuation.yield(index)
            }
            continuation.finish()
        }.map { index in
            if index > 0 {
                try await Task.sleep(nanoseconds: 500_000_000)
            }
            return index < 8 ? "tick\n" : ""
        }
        return context.res.sendStream(chunks)
    case "streamEmpty":
        let chunks = AsyncStream<String> { continuation in
            continuation.finish()
        }
        return context.res.sendStream(chunks, statusCode: 200)
    case "streamSingle":
        let chunks = AsyncStream<String> { continuation in
            continuation.yield("only\n")
            continuation.finish()
        }
        return context.res.sendStream(chunks)
    case "streamLong":
        let chunks = AsyncStream<String> { continuation in
            for index in 0 ..< 10000 {
                continuation.yield("chunk-\(index)\n")
            }
            continuation.finish()
        }
        return context.res.sendStream(chunks)
    case "streamBinary":
        let chunks = AsyncStream<Data> { continuation in
            continuation.yield(Data(UInt8(0) ... 127))
            continuation.yield(Data(UInt8(128) ... 255))
            continuation.finish()
        }
        return context.res.sendStream(chunks)
    case "streamJson":
        let chunks = AsyncStream<Int> { continuation in
            for n in 1 ... 3 {
                continuation.yield(n)
            }
            continuation.finish()
        }.map { n in
            if n > 1 {
                try await Task.sleep(nanoseconds: 100_000_000)
            }
            return try JSONSerialization.data(withJSONObject: ["n": n]) + Data("\n".utf8)
        }
        return context.res.sendStream(chunks, statusCode: 200, headers: ["content-type": "application/x-ndjson"])
    case "streamErrorStart":
        let chunks = AsyncThrowingStream<String, Error> { continuation in
            continuation.finish(throwing: annotatedError(NSError(domain: "Stream failed early", code: 500)))
        }
        return context.res.sendStream(chunks)
    case "envVars":
        return try context.res.json([
            "var": ProcessInfo.processInfo.environment["CUSTOM_ENV_VAR"],
            "emptyVar": ProcessInfo.processInfo.environment["NOT_DEFINED_VAR"],
        ])
    case "logs":
        context.log("Debug log")
        context.error("Error log")

        context.log("Log+With+Plus+Symbol")

        context.log(42)
        context.log(4.2)
        context.log(true)
        context.log(["objectKey": "objectValue"])
        context.log(["arrayValue"])

        context.log(String(repeating: "A", count: 9000))
        context.error(String(repeating: "B", count: 9000))

        // TODO: Implement as soon as possible
        // Swift doesn't support native log capturing
        context.log("Native log")
        context.log("Native logs detected. Use context.log() or context.error() for better experience.")

        return context.res.text("")
    case "library":
        let httpClient = HTTPClient(eventLoopGroupProvider: .createNew)
        let request = HTTPClientRequest(url: "https://dummyjson.com/todos/\(context.req.bodyRaw)")
        let response = try await httpClient.execute(request, timeout: .seconds(30))
        let data = try await response.body.collect(upTo: 1024 * 1024)
        let todo = try JSONSerialization.jsonObject(with: data, options: []) as? [String: Any]

        return try context.res.json([
            "todo": todo,
        ])
    case "timeout":
        context.log("Timeout start.")

        try await Task.sleep(nanoseconds: 3_000_000_000)
        try Task.checkCancellation()

        context.log("Timeout end.")
        return context.res.text("Successful response.")
    case "deprecatedMethods":
        return context.res.send(context.req.bodyRaw)
    case "deprecatedMethodsUntypedBody":
        return context.res.send("50") // Send only supported String
    case "errorTest":
        context.log("Before error...")
        throw annotatedError(NSError(domain: "Error!", code: 500))
    default:
        throw annotatedError(NSError(domain: "Unknown action", code: 500))
    }
}
