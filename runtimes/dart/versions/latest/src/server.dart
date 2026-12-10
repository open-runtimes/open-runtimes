import 'dart:convert';
import 'dart:async';
import 'dart:io';
import 'dart:typed_data' show Uint8List;

import 'package:shelf/shelf.dart' as shelf;
import 'package:shelf/shelf_io.dart' as shelf_io;

import '{entrypoint}' as user_code;
import 'config.dart' as config;
import 'function_types.dart';
import 'logger.dart';

int? _parseContentLength(String? header) {
  if (header == null || header.isEmpty) {
    return null;
  }

  final int? value = int.tryParse(header);
  if (value == null || value < 0) {
    return null;
  }

  return value;
}

Future<Uint8List> _readRequestBody(
  Stream<List<int>> bodyStream,
  int maxSize,
  int? contentLength,
) async {
  if (contentLength != null && contentLength > maxSize) {
    throw 'Request body size exceeds the size limit.';
  }

  if (contentLength != null) {
    final Uint8List body = Uint8List(contentLength);
    int offset = 0;
    bool exceeded = false;

    await for (final List<int> chunk in bodyStream) {
      if (exceeded || chunk.isEmpty) {
        continue;
      }

      final int end = offset + chunk.length;
      if (end > maxSize || end > contentLength) {
        exceeded = true;
        continue;
      }

      body.setRange(offset, end, chunk);
      offset = end;
    }

    if (exceeded) {
      throw 'Request body size exceeds the size limit.';
    }

    if (offset == contentLength) {
      return body;
    }

    return Uint8List.view(body.buffer, 0, offset);
  }

  final BytesBuilder builder = BytesBuilder();
  int received = 0;
  bool exceeded = false;

  await for (final List<int> chunk in bodyStream) {
    if (exceeded) {
      continue;
    }
    received += chunk.length;
    if (received > maxSize) {
      exceeded = true;
      continue;
    }
    builder.add(chunk);
  }

  if (exceeded) {
    throw 'Request body size exceeds the size limit.';
  }

  return builder.takeBytes();
}

/// Converts a shelf Response returned by the function into the
/// {body, statusCode, headers} shape that context.res.* produces, or the
/// {stream, statusCode, headers} shape of context.res.sendStream() unless the
/// body is empty.
Future<Map<String, dynamic>> fromNativeResponse(shelf.Response response) async {
  // Keep repeated headers (notably set-cookie) as lists instead of the
  // comma-joined form of response.headers. The server computes
  // content-length and transfer-encoding from the body.
  final Map<String, Object> headers = {};
  response.headersAll.forEach((String key, List<String> values) {
    headers[key] = values.length == 1 ? values.first : values;
  });
  headers
    ..remove('content-length')
    ..remove('transfer-encoding');

  if (!response.isEmpty) {
    return {
      'stream': response.read(),
      'statusCode': response.statusCode,
      'headers': headers,
    };
  }

  final BytesBuilder builder = BytesBuilder(copy: false);
  await for (final List<int> chunk in response.read()) {
    builder.add(chunk);
  }

  return {
    'body': builder.takeBytes(),
    'statusCode': response.statusCode,
    'headers': headers,
  };
}

Future<shelf.Response> action(
  Logger logger,
  dynamic req,
  Future<void> done,
) async {
  int? safeTimeout = null;
  String timeout = req.headers['x-open-runtimes-timeout'] ?? '';
  if (timeout.isNotEmpty) {
    safeTimeout = int.tryParse(timeout);
    if (safeTimeout == null || safeTimeout == 0) {
      return shelf.Response(
        500,
        body: 'Header "x-open-runtimes-timeout" must be an integer greater than 0.',
      );
    }
  }

  if (config.secret != '' &&
      (req.headers['x-open-runtimes-secret'] ?? '') != config.secret) {
    return shelf.Response(
      500,
      body: 'Unauthorized. Provide correct "x-open-runtimes-secret" header.',
    );
  }

  int maxSize = 20 * 1024 * 1024;
  final int? contentLength = _parseContentLength(req.headers['content-length']);
  final List<int> bodyBinary = await _readRequestBody(
    req.read(),
    maxSize,
    contentLength,
  );

  String method = req.method;
  Map<String, dynamic> headers = {};

  for (MapEntry entry in req.headers.entries) {
    String header = entry.key.toLowerCase();
    if (!header.startsWith('x-open-runtimes-')) {
      headers[header] = entry.value;
    }
  }

  config.headers.forEach((key, value) {
    headers[key.toLowerCase()] = '${value}';
  });

  String hostHeader = req.headers['host'] ?? '';

  String path = req.requestedUri.path;
  String host = '';
  String scheme = req.headers['x-forwarded-proto'] ?? 'http';
  String defaultPort = scheme == 'https' ? '443' : '80';
  int port = int.parse(defaultPort);
  String queryString = req.requestedUri.query;
  Map<String, String> query = {};

  if (hostHeader.contains(':')) {
    host = hostHeader.split(':')[0];
    port = int.parse(hostHeader.split(':')[1]);
  } else {
    host = hostHeader;
    port = int.parse(defaultPort);
  }

  for (final param in queryString.split("&")) {
    final parts = param.split("=");

    final key = parts[0];
    final value = parts.sublist(1).join('=');

    if (key != null && !key.isEmpty) {
      query[key] = value;
    }
  }

  String url = scheme + '://' + host;

  if (port != int.parse(defaultPort)) {
    url += ':' + port.toString();
  }

  url += path;

  if (!queryString.isEmpty) {
    url += '?' + queryString;
  }

  RuntimeRequest contextReq = new RuntimeRequest(
    method: method,
    scheme: scheme,
    host: host,
    port: port,
    path: path,
    query: query,
    queryString: queryString,
    headers: headers,
    bodyBinary: bodyBinary,
    url: url,
    // The original body stream was consumed above; hand out a copy that
    // carries the buffered body so it can be read again.
    raw: req.change(body: bodyBinary),
  );
  RuntimeResponse contextRes = new RuntimeResponse();
  RuntimeContext context = new RuntimeContext(contextReq, contextRes, logger);

  final ZoneSpecification nativeLogs = ZoneSpecification(
    print: (Zone self, ZoneDelegate parent, Zone zone, String line) {
      logger.write(line, Logger.TYPE_LOG, true);
    },
  );
  final Stopwatch execution = Stopwatch()..start();
  Future<dynamic> execute() async {
    dynamic result = await user_code.main(context);
    if (result is shelf.Response) {
      result = await fromNativeResponse(result);
    }
    return result;
  }

  dynamic output = null;
  StreamSubscription<List<int>>? subscription;
  List<int>? first;
  try {
    await runZoned(() async {
      if (safeTimeout != null) {
        dynamic result = await Future.any(<Future<dynamic>>[
          Future.delayed(Duration(seconds: safeTimeout)),
          execute(),
        ]);

        if (result != null) {
          output = result;
        } else {
          context.error('Execution timed out.');
          output = context.res.text('', 500, const {});
        }
      } else {
        output = await execute();
      }

      // Pull the first chunk before the status so early failures act like main.
      if (output is Map && output['stream'] != null) {
        final Completer<List<int>?> pulled = Completer();
        subscription = (output['stream'] as Stream<dynamic>)
            .map<List<int>>(
              (chunk) => chunk is String ? utf8.encode(chunk) : chunk,
            )
            .listen(
              (chunk) {
                subscription!.pause();
                pulled.complete(chunk);
              },
              onError: pulled.completeError,
              onDone: () => pulled.complete(null),
              cancelOnError: true,
            );

        Future<List<int>?> pull = pulled.future;
        if (safeTimeout != null) {
          pull = pull.timeout(
            Duration(seconds: safeTimeout) - execution.elapsed,
            onTimeout: () {
              subscription!.cancel();
              context.error('Execution timed out.');
              output = context.res.text('', 500, const {});
              return null;
            },
          );
        }
        first = await pull;
      }
    }, zoneSpecification: nativeLogs);
  } catch (e, s) {
    context.error(e.toString());
    context.error(s.toString());
    output = context.res.text('', 500, const {});
  }

  if (output == null) {
    context.error(
      'Return statement missing. return context.res.empty() if no response is expected.',
    );
    output = context.res.text('', 500, const {});
  }

  output['body'] = output['body'] ?? '';
  output['statusCode'] = output['statusCode'] ?? 200;
  output['headers'] = output['headers'] ?? {};

  // Values are either a String or a List<String> for repeated headers.
  Map<String, Object> responseHeaders = {};

  for (MapEntry entry in output['headers'].entries) {
    String header = entry.key.toLowerCase();
    if (!header.startsWith('x-open-runtimes-')) {
      responseHeaders[header] = entry.value;
    }
  }

  Object? contentTypeHeader = responseHeaders['content-type'];
  if (contentTypeHeader is List) {
    contentTypeHeader = contentTypeHeader.isEmpty
        ? null
        : contentTypeHeader.first;
  }
  String contentTypeValue = (contentTypeHeader as String? ?? 'text/plain')
      .toLowerCase();
  Encoding? encoding = null;

  if (contentTypeValue.contains('charset=')) {
    encoding = Encoding.getByName(contentTypeValue.split('charset=')[1]);
  } else if (!contentTypeValue.startsWith('multipart/')) {
    contentTypeValue += '; charset=utf-8';
    encoding = Encoding.getByName('utf-8');
  }
  responseHeaders['content-type'] = contentTypeValue;

  responseHeaders['x-open-runtimes-log-id'] = logger.id;

  if (output['stream'] != null) {
    responseHeaders.remove('content-length');

    Duration? idle = safeTimeout == null
        ? null
        : Duration(seconds: safeTimeout);

    return shelf.Response(
      output['statusCode'],
      body: _streamBody(subscription!, first, context, idle, done),
      headers: responseHeaders,
      context: {'shelf.io.buffer_output': false},
    );
  }

  await logger.end();

  return shelf.Response(
    output['statusCode'],
    encoding: encoding,
    body: output['body'],
    headers: responseHeaders,
  );
}

Stream<List<int>> _streamBody(
  StreamSubscription<List<int>> subscription,
  List<int>? first,
  RuntimeContext context,
  Duration? timeout,
  Future<void> done,
) {
  final controller = StreamController<List<int>>();
  Timer? timer;
  bool finished = false;

  Future<void> finish([Object? error, StackTrace? stackTrace]) async {
    if (finished) {
      return;
    }
    finished = true;
    timer?.cancel();
    subscription.cancel();

    if (error != null) {
      context.error(error.toString());
    }
    if (stackTrace != null) {
      context.error(stackTrace.toString());
    }
    await context.logger.end();

    if (error != null) {
      controller.addError(error);
    }
    controller.close();
  }

  controller.onListen = () {
    if (first == null) {
      finish();
      return;
    }

    // The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
    void arm() {
      if (timeout != null) {
        timer?.cancel();
        timer = Timer(timeout, () => finish('Execution timed out.'));
      }
    }

    controller.add(first);
    subscription
      ..onData((chunk) {
        controller.add(chunk);
        // Sending nothing must not reset the timeout
        if (chunk.isNotEmpty) {
          arm();
        }
      })
      ..onError(finish)
      ..onDone(finish)
      ..resume();

    arm();
  };
  controller.onPause = () => subscription.pause();
  controller.onResume = () => subscription.resume();
  // Dart 2.16 never cancels the body when the client disconnects.
  done.then((_) => finish(), onError: (_) => finish());

  return controller.stream;
}

void main() async {
  final server = await HttpServer.bind('0.0.0.0', 3000);
  runZonedGuarded(
    () => server.listen(
      (request) => shelf_io.handleRequest(request, (req) async {
        if (req.url.path == '__opr/health') {
          return shelf.Response(200, body: 'OK');
        }
        if (req.url.path == '__opr/timings') {
          String timings = await File('/mnt/telemetry/timings.txt')
              .readAsString();
          return shelf.Response.ok(
            timings,
            headers: {'content-type': 'text/plain; charset=utf-8'},
          );
        }

        Logger logger = new Logger(
          req.headers['x-open-runtimes-logging'],
          req.headers['x-open-runtimes-log-id'],
        );

        try {
          return await action(logger, req, request.response.done);
        } catch (e, s) {
          logger.write(e, Logger.TYPE_ERROR);
          logger.write(s, Logger.TYPE_ERROR);

          Map<String, String> responseHeaders = {};
          responseHeaders['x-open-runtimes-log-id'] = logger.id;
          await logger.end();

          return shelf.Response(
            500,
            encoding: Encoding.getByName('utf-8'),
            body: '',
            headers: responseHeaders,
          );
        }
      }),
    ),
    (error, stackTrace) => stderr.writeln('$error\n$stackTrace'),
  );

  final subscriptions = <StreamSubscription<ProcessSignal>>[];
  bool stopping = false;
  Future<void> shutdown(ProcessSignal signal) async {
    if (stopping) return;
    stopping = true;
    await server.close(force: false);
    // close() stops accepting but active responses still need the event loop.
    for (final subscription in subscriptions) {
      await subscription.cancel();
    }
  }

  subscriptions.add(ProcessSignal.sigterm.watch().listen(shutdown));
  subscriptions.add(ProcessSignal.sigint.watch().listen(shutdown));

  print("HTTP server successfully started!");
}
