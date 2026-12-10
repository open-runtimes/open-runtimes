package io.openruntimes.kotlin

import com.google.gson.Gson
import kotlinx.coroutines.coroutineScope
import kotlinx.coroutines.delay
import kotlinx.coroutines.flow.emptyFlow
import kotlinx.coroutines.flow.flow
import kotlinx.coroutines.flow.flowOf
import org.apache.commons.lang3.StringUtils
import java.io.BufferedReader
import java.io.InputStreamReader
import java.net.HttpURLConnection
import java.net.URL
import java.security.MessageDigest
import java.security.NoSuchAlgorithmException

public class Tests {
    @Throws(Exception::class)
    suspend fun main(context: RuntimeContext): RuntimeOutput {
        when (context.req.headers["x-action"]) {
            "plaintextResponse" -> {
                // Resolved from the user's own dependency file, not bundled by the runtime
                return context.res.text(StringUtils.normalizeSpace("Hello  World  👋"))
            }
            "jsonResponse" -> {
                return context.res.json(
                    mutableMapOf(
                        "json" to true,
                        "message" to "Developers are awesome.",
                    ),
                )
            }
            "customCharsetResponse" -> {
                return context.res.text(
                    "ÅÆ",
                    200,
                    mutableMapOf(
                        "content-type" to "text/plain; charset=iso-8859-1",
                    ),
                )
            }
            "uppercaseCharsetResponse" -> {
                return context.res.text(
                    "ÅÆ",
                    200,
                    mutableMapOf(
                        "content-type" to "TEXT/PLAIN",
                    ),
                )
            }
            "multipartResponse" -> {
                return context.res.text(
                    """--12345
Content-Disposition: form-data; name=\"partOne\"

Why just have one part?
--12345
Content-Disposition: form-data; name=\"partTwo\"

When you can have two!
--12345--""",
                    200,
                    mutableMapOf(
                        "content-type" to "multipart/form-data; boundary=12345",
                    ),
                )
            }
            "redirectResponse" -> {
                return context.res.redirect("https://github.com/")
            }
            "emptyResponse" -> {
                return context.res.empty()
            }
            "noResponse" -> {
                context.res.text("This should be ignored, as it is not returned.")

                // Simulate test data. Return nessessary in Java
                context.error("Return statement missing. return context.res.empty() if no response is expected.")
                return context.res.text("", 500)
            }
            "doubleResponse" -> {
                context.res.text("This should be ignored.")
                return context.res.text("This should be returned.")
            }
            "enforcedHeaders" -> {
                return context.res.json(
                    mutableMapOf(
                        "x-custom" to context.req.headers.getOrDefault("x-custom", ""),
                        "x-custom-uppercase" to context.req.headers.getOrDefault("x-custom-uppercase", ""),
                        "x-open-runtimes-custom" to context.req.headers.getOrDefault("x-open-runtimes-custom", ""),
                    ),
                )
            }
            "headersResponse" -> {
                return context.res.text(
                    "OK",
                    200,
                    mutableMapOf(
                        "first-header" to "first-value",
                        "second-header" to context.req.headers.getOrDefault("x-open-runtimes-custom-in-header", "missing"),
                        "cookie" to context.req.headers.getOrDefault("cookie", "missing"),
                        "x-open-runtimes-custom-out-header" to "third-value",
                    ),
                )
            }
            "statusResponse" -> {
                return context.res.text("FAIL", 404)
            }
            "requestMethod" -> {
                return context.res.text(context.req.method)
            }
            "requestUrl" -> {
                return context.res.json(
                    mutableMapOf(
                        "url" to context.req.url,
                        "port" to context.req.port,
                        "path" to context.req.path,
                        "query" to context.req.query,
                        "queryString" to context.req.queryString,
                        "scheme" to context.req.scheme,
                        "host" to context.req.host,
                    ),
                )
            }
            "rawRequest" -> {
                val raw = context.req.raw
                return context.res.json(
                    mutableMapOf(
                        "method" to raw.method(),
                        "path" to raw.path(),
                        "bodyText" to raw.body(),
                        "controlHeader" to (raw.header("x-open-runtimes-custom-header") ?: ""),
                    ),
                )
            }
            "requestHeaders" -> {
                return context.res.json(context.req.headers as MutableMap<String, Any>)
            }
            "requestBodyText" -> {
                return context.res.text(context.req.bodyText)
            }
            "requestBodyJson" -> {
                return context.res.json(context.req.bodyJson)
            }
            "requestBodyBinary" -> {
                return context.res.binary(context.req.bodyBinary)
            }
            "requestBodyTextAuto" -> {
                return context.res.text(context.req.body as String)
            }
            "requestBodyJsonAuto" -> {
                return context.res.json(context.req.body as MutableMap<String, Any>)
            }
            "binaryResponse1" -> {
                val bytes: ByteArray =
                    byteArrayOf(
                        0.toByte(),
                        10.toByte(),
                        255.toByte(),
                    )
                return context.res.binary(bytes); // ByteArray
            }
            "binaryResponse2" -> {
                val bytes: Array<Byte> =
                    arrayOf(
                        0.toByte(),
                        20.toByte(),
                        255.toByte(),
                    )
                return context.res.binary(bytes.toByteArray()); // Array<Byte>
            }
            "binaryResponse3" -> {
                var bytes: ByteArray =
                    byteArrayOf(
                        0.toByte(),
                        30.toByte(),
                        255.toByte(),
                    )
                return context.res.binary(bytes); // Just a filler
            }
            "binaryResponse4" -> {
                var bytes: ByteArray =
                    byteArrayOf(
                        0.toByte(),
                        40.toByte(),
                        255.toByte(),
                    )
                return context.res.binary(bytes); // Just a filler
            }
            "binaryResponse5" -> {
                var bytes: ByteArray =
                    byteArrayOf(
                        0.toByte(),
                        50.toByte(),
                        255.toByte(),
                    )
                return context.res.binary(bytes); // Just a filler
            }
            "binaryResponseLarge" -> {
                val bytes: ByteArray = context.req.bodyBinary
                var md5Digest: MessageDigest? = null
                try {
                    md5Digest = MessageDigest.getInstance("MD5")
                } catch (e: NoSuchAlgorithmException) {
                }
                md5Digest!!.update(bytes)
                val digestBytes: ByteArray = md5Digest!!.digest()
                val hex: String = bytesToHex(digestBytes).lowercase()
                return context.res.text(
                    hex,
                    200,
                    mapOf(
                        "x-method" to context.req.method,
                    ),
                )
            }
            "streamResponse" -> {
                return context.res.sendStream(
                    flow {
                        context.log("Stream log.")
                        emit("first\n")
                        delay(1000)
                        emit("second\n")
                        delay(1000)
                        emit("third\n")
                    },
                    201,
                    mapOf("x-stream" to "yes"),
                )
            }
            "streamException" -> {
                return context.res.sendStream(
                    flow {
                        emit("first\n")
                        throw Exception("Stream failed")
                    },
                )
            }
            "streamTimeout" -> {
                delay(1000)
                return context.res.sendStream(
                    flow {
                        emit("first\n")
                        delay(5000)
                        emit("second\n")
                    },
                )
            }
            "streamActive" -> {
                return context.res.sendStream(
                    flow {
                        repeat(8) {
                            emit("tick\n")
                            delay(500)
                        }
                    },
                )
            }
            "streamEmpty" -> {
                return context.res.sendStream(emptyFlow(), 200)
            }
            "streamSingle" -> {
                return context.res.sendStream(flowOf("only\n"), 200)
            }
            "streamLong" -> {
                return context.res.sendStream(
                    flow {
                        for (i in 0 until 10000) {
                            emit("chunk-$i\n")
                        }
                    },
                    200,
                )
            }
            "streamBinary" -> {
                return context.res.sendStream(
                    flowOf(
                        ByteArray(128) { it.toByte() },
                        ByteArray(128) { (it + 128).toByte() },
                    ),
                    200,
                )
            }
            "streamJson" -> {
                val gson = Gson()
                return context.res.sendStream(
                    flow {
                        for (n in 1..3) {
                            if (n > 1) {
                                delay(100)
                            }
                            emit(gson.toJson(mapOf("n" to n)) + "\n")
                        }
                    },
                    200,
                    mapOf("content-type" to "application/x-ndjson"),
                )
            }
            "streamErrorStart" -> {
                return context.res.sendStream(
                    flow<Any> {
                        throw Exception("Stream failed early")
                    },
                )
            }
            "envVars" -> {
                return context.res.json(
                    mutableMapOf(
                        "var" to System.getenv().getOrDefault("CUSTOM_ENV_VAR", null),
                        "emptyVar" to System.getenv().getOrDefault("NOT_DEFINED_VAR", null),
                    ),
                )
            }
            "logs" -> {
                System.out.println("Native log")
                context.log("Debug log")
                context.error("Error log")

                context.log("Log+With+Plus+Symbol")

                context.log(42)
                context.log(4.2)
                context.log(true)

                context.log(
                    mutableListOf(
                        "arrayValue",
                    ),
                )

                context.log(
                    mutableMapOf(
                        "objectKey" to "objectValue",
                    ),
                )

                context.log(CharArray(9000) { 'A' }.concatToString())
                context.error(CharArray(9000) { 'B' }.concatToString())

                return context.res.text("")
            }
            "library" -> {
                val gson = Gson()

                val url = URL("https://dummyjson.com/todos/" + context.req.bodyRaw)
                val con =
                    (url.openConnection() as HttpURLConnection).apply {
                        requestMethod = "GET"
                        responseCode
                    }

                val todoString =
                    buildString {
                        BufferedReader(InputStreamReader(con.inputStream)).useLines { lines ->
                            lines.forEach { append(it) }
                        }
                    }

                con.disconnect()

                val todo =
                    gson.fromJson<Map<String, Any>>(
                        todoString,
                        MutableMap::class.java,
                    )

                return context.res.json(
                    mutableMapOf(
                        "todo" to todo,
                    ),
                )
            }
            "timeout" -> {
                context.log("Timeout start.")

                coroutineScope {
                    delay(3000)
                }

                context.log("Timeout end.")
                return context.res.text("Successful response.")
            }
            "deprecatedMethods" -> {
                return context.res.send(context.req.bodyRaw)
            }
            "deprecatedMethodsUntypedBody" -> {
                return context.res.send("50"); // Send only supported String
            }
            "spreadOperatorLogs" -> {
                var engine = "open-runtimes"
                context.log("engine:", engine)
                context.error("engine:", engine)
                return context.res.text("OK")
            }
            "errorTest" -> {
                context.log("Before error...")
                throw Exception("Error!")
            }
            else -> {
                throw Exception("Unknown action")
            }
        }
    }

    fun bytesToHex(bytes: ByteArray): String {
        val result = CharArray(bytes.size * 2)

        for (index in bytes.indices) {
            val v = bytes[index].toInt()

            val upper = (v ushr 4) and 0xF
            result[index * 2] = (upper + (if (upper < 10) 48 else 65 - 10)).toChar()

            val lower = v and 0xF
            result[index * 2 + 1] = (lower + (if (lower < 10) 48 else 65 - 10)).toChar()
        }

        return result.concatToString()
    }
}
