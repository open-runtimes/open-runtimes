using System;
using System.Collections;
using System.IO;
using System.Net.Http;
using System.Text.Json;
using System.Threading.Tasks;

namespace DotNetRuntime
{
    public class Handler
    {
        static readonly HttpClient http = new HttpClient();

        public async Task<RuntimeOutput> Main(RuntimeContext context)
        {
            var Action = context.Req.Headers.TryGetValue("x-action", out string ActionValue)
                ? ActionValue
                : "";

            switch (Action)
            {
                case "plaintextResponse":
                    return context.Res.Text("Hello World 👋");
                case "jsonResponse":
                    return context.Res.Json(
                        new Dictionary<string, object?>()
                        {
                            { "json", true },
                            { "message", "Developers are awesome." },
                        }
                    );
                case "customCharsetResponse":
                    return context.Res.Text(
                        "ÅÆ",
                        200,
                        new Dictionary<string, string>()
                        {
                            { "content-type", "text/plain; charset=iso-8859-1" },
                        }
                    );
                case "uppercaseCharsetResponse":
                    return context.Res.Text(
                        "ÅÆ",
                        200,
                        new Dictionary<string, string>() { { "content-type", "TEXT/PLAIN" } }
                    );
                case "multipartResponse":
                    return context.Res.Text(
                        @"--12345
Content-Disposition: form-data; name=""partOne""

Why just have one part?
--12345
Content-Disposition: form-data; name=""partTwo""

When you can have two!
--12345--",
                        200,
                        new Dictionary<string, string>()
                        {
                            { "content-type", "multipart/form-data; boundary=12345" },
                        }
                    );
                case "redirectResponse":
                    return context.Res.Redirect("https://github.com/");
                case "emptyResponse":
                    return context.Res.Empty();
                case "noResponse":
                    context.Res.Text("This should be ignored, as it is not returned.");

                    // Simulate test data. Return nessessary in Java
                    context.Error(
                        "Return statement missing. return context.Res.Empty() if no response is expected."
                    );
                    return context.Res.Text("", 500);
                case "doubleResponse":
                    context.Res.Text("This should be ignored.");
                    return context.Res.Text("This should be returned.");
                case "headersResponse":
                    var headers = new Dictionary<string, string>();
                    headers.Add("first-header", "first-value");
                    var SecondHeader = context.Req.Headers.TryGetValue(
                        "x-open-runtimes-custom-in-header",
                        out string secondHeaderValue
                    )
                        ? secondHeaderValue
                        : "missing";
                    headers.Add("second-header", SecondHeader);
                    var cookieHeader = context.Req.Headers.TryGetValue(
                        "cookie",
                        out string cookieHeaderValue
                    )
                        ? cookieHeaderValue
                        : "missing";
                    headers.Add("cookie", cookieHeader);
                    headers.Add("x-open-runtimes-custom-out-header", "third-value");
                    return context.Res.Text("OK", 200, headers);
                case "statusResponse":
                    return context.Res.Text("FAIL", 404);
                case "requestMethod":
                    return context.Res.Text(context.Req.Method);
                case "requestUrl":
                    return context.Res.Json(
                        new Dictionary<string, object?>()
                        {
                            { "url", context.Req.Url },
                            { "port", context.Req.Port },
                            { "path", context.Req.Path },
                            { "query", context.Req.Query },
                            { "queryString", context.Req.QueryString },
                            { "scheme", context.Req.Scheme },
                            { "host", context.Req.Host },
                        }
                    );
                case "enforcedHeaders":
                    var xCustom = context.Req.Headers.TryGetValue(
                        "x-custom",
                        out string xCustomValue
                    )
                        ? xCustomValue
                        : "";
                    var xCustomUppercase = context.Req.Headers.TryGetValue(
                        "x-custom-uppercase",
                        out string xCustomUppercaseValue
                    )
                        ? xCustomUppercaseValue
                        : "";
                    var xOpenRuntimesCustom = context.Req.Headers.TryGetValue(
                        "x-open-runtimes-custom",
                        out string xOpenRuntimesCustomValue
                    )
                        ? xOpenRuntimesCustomValue
                        : "";

                    return context.Res.Json(
                        new()
                        {
                            { "x-custom", xCustom },
                            { "x-custom-uppercase", xCustomUppercase },
                            { "x-open-runtimes-custom", xOpenRuntimesCustom },
                        }
                    );
                case "rawRequest":
                    var raw = context.Req.Raw;
                    raw.Body.Position = 0;
                    var rawBody = await new StreamReader(raw.Body).ReadToEndAsync();
                    return context.Res.Json(
                        new Dictionary<string, object?>()
                        {
                            { "method", raw.Method },
                            { "path", raw.Path.Value },
                            { "bodyText", rawBody },
                            {
                                "controlHeader",
                                raw.Headers.TryGetValue(
                                    "x-open-runtimes-custom-header",
                                    out var controlHeader
                                )
                                    ? controlHeader.ToString()
                                    : ""
                            },
                        }
                    );
                case "requestHeaders":
                    var json = new Dictionary<string, object>();

                    foreach (var entry in context.Req.Headers)
                    {
                        json.Add(entry.Key, entry.Value);
                    }

                    return context.Res.Json(json);
                case "requestBodyText":
                    return context.Res.Text(context.Req.BodyText);
                case "requestBodyJson":
                    return context.Res.Json(context.Req.BodyJson);
                case "requestBodyBinary":
                    return context.Res.Binary(context.Req.BodyBinary);
                case "requestBodyTextAuto":
                    return context.Res.Text((string)context.Req.Body);
                case "requestBodyJsonAuto":
                    return context.Res.Json((Dictionary<string, object>)context.Req.Body);
                case "binaryResponse1":
                    byte[] bytes1 = new byte[] { 0, 10, 255 };
                    return context.Res.Binary(bytes1); // byte[]
                case "binaryResponse2":
                    byte[] bytes2 = new byte[] { 0, 20, 255 };
                    return context.Res.Binary(bytes2); // Just a filler
                case "binaryResponse3":
                    byte[] bytes3 = new byte[] { 0, 30, 255 };
                    return context.Res.Binary(bytes3); // Just a filler
                case "binaryResponse4":
                    byte[] bytes4 = new byte[] { 0, 40, 255 };
                    return context.Res.Binary(bytes4); // Just a filler
                case "binaryResponse5":
                    byte[] bytes5 = new byte[] { 0, 50, 255 };
                    return context.Res.Binary(bytes5); // Just a filler
                case "binaryResponseLarge":
                    byte[] bytes = context.Req.BodyBinary;
                    byte[] hash;
                    using (var md5 = System.Security.Cryptography.MD5.Create())
                    {
                        md5.TransformFinalBlock(bytes, 0, bytes.Length);
                        hash = md5.Hash;
                    }
                    string hex = BitConverter.ToString(hash).Replace("-", "").ToLower();
                    return context.Res.Text(hex, 200, new() { { "x-method", context.Req.Method } });
                case "streamResponse":
                    async IAsyncEnumerable<object> StreamChunks()
                    {
                        context.Log("Stream log.");
                        yield return "first\n";
                        await Task.Delay(1000);
                        yield return "second\n";
                        await Task.Delay(1000);
                        yield return "third\n";
                    }
                    return context.Res.SendStream(
                        StreamChunks(),
                        201,
                        new() { { "x-stream", "yes" } }
                    );
                case "streamException":
                    async IAsyncEnumerable<object> FailingChunks()
                    {
                        yield return "first\n";
                        throw new Exception("Stream failed");
                    }
                    return context.Res.SendStream(FailingChunks());
                case "streamTimeout":
                    async IAsyncEnumerable<object> SlowChunks()
                    {
                        yield return "first\n";
                        await Task.Delay(5000);
                        yield return "second\n";
                    }
                    await Task.Delay(1000);
                    return context.Res.SendStream(SlowChunks());
                case "streamActive":
                    async IAsyncEnumerable<object> ActiveChunks()
                    {
                        for (var i = 0; i < 8; i++)
                        {
                            yield return "tick\n";
                            await Task.Delay(500);
                        }
                    }
                    return context.Res.SendStream(ActiveChunks());
                case "streamEmpty":
                    async IAsyncEnumerable<object> EmptyChunks()
                    {
                        yield break;
                    }
                    return context.Res.SendStream(EmptyChunks(), 200);
                case "streamSingle":
                    async IAsyncEnumerable<object> SingleChunk()
                    {
                        yield return "only\n";
                    }
                    return context.Res.SendStream(SingleChunk());
                case "streamLong":
                    async IAsyncEnumerable<object> LongChunks()
                    {
                        for (var i = 0; i < 10000; i++)
                        {
                            yield return "chunk-" + i + "\n";
                        }
                    }
                    return context.Res.SendStream(LongChunks());
                case "streamBinary":
                    async IAsyncEnumerable<object> BinaryChunks()
                    {
                        var low = new byte[128];
                        var high = new byte[128];
                        for (var i = 0; i < 128; i++)
                        {
                            low[i] = (byte)i;
                            high[i] = (byte)(i + 128);
                        }
                        yield return low;
                        yield return high;
                    }
                    return context.Res.SendStream(BinaryChunks());
                case "streamJson":
                    async IAsyncEnumerable<object> JsonChunks()
                    {
                        for (var n = 1; n <= 3; n++)
                        {
                            if (n > 1)
                            {
                                await Task.Delay(100);
                            }
                            yield return JsonSerializer.Serialize(
                                new Dictionary<string, object> { { "n", n } }
                            ) + "\n";
                        }
                    }
                    return context.Res.SendStream(
                        JsonChunks(),
                        200,
                        new() { { "content-type", "application/x-ndjson" } }
                    );
                case "streamErrorStart":
                    async IAsyncEnumerable<object> EarlyFailingChunks()
                    {
                        throw new Exception("Stream failed early");
                        yield break;
                    }
                    return context.Res.SendStream(EarlyFailingChunks());
                case "envVars":
                    return context.Res.Json(
                        new Dictionary<string, object?>()
                        {
                            { "var", Environment.GetEnvironmentVariable("CUSTOM_ENV_VAR") ?? null },
                            {
                                "emptyVar",
                                Environment.GetEnvironmentVariable("NOT_DEFINED_VAR") ?? null
                            },
                        }
                    );
                case "logs":
                    Console.WriteLine("Native log");
                    context.Log("Debug log");
                    context.Error("Error log");

                    context.Log("Log+With+Plus+Symbol");

                    context.Log(42);
                    context.Log(4.2);
                    context.Log(true);

                    var Obj = new Dictionary<string, string>();
                    Obj.Add("objectKey", "objectValue");

                    context.Log(Obj);

                    var Arr = new List<string>();
                    Arr.Add("arrayValue");

                    context.Log(Arr);

                    context.Log(new string('A', 9000));
                    context.Error(new string('B', 9000));

                    return context.Res.Text("");
                case "library":
                    var response = await http.GetStringAsync(
                        $"https://dummyjson.com/todos/{context.Req.BodyRaw}"
                    );
                    var todo = JsonSerializer.Deserialize<Dictionary<string, object>>(response)
                        ?? new Dictionary<string, object>();

                    return context.Res.Json(new Dictionary<string, object?>() { { "todo", todo } });
                case "timeout":
                    context.Log("Timeout start.");

                    await Task.Delay(3000);

                    context.Log("Timeout end.");
                    return context.Res.Text("Successful response.");
                case "deprecatedMethods":
                    return context.Res.Send(context.Req.BodyRaw);
                case "deprecatedMethodsUntypedBody":
                    return context.Res.Send("50"); // Send only supported String
                case "errorTest":
                    context.Log("Before error...");
                    throw new Exception("Error!");
                default:
                    throw new Exception("Unknown action");
            }
        }
    }
}
