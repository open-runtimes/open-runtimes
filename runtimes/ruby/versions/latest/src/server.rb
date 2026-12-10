require 'sinatra'
require 'json'
require 'timeout'

require_relative 'config.rb'
require_relative 'types.rb'
require_relative 'logger.rb'
require_relative 'execute.rb'

USER_CODE_PATH = '/usr/local/server/src/function';

def action(request, response, logger)
  safe_timeout = nil

  if request.env.key?('HTTP_X_OPEN_RUNTIMES_TIMEOUT')
    timeout = request.env['HTTP_X_OPEN_RUNTIMES_TIMEOUT'].to_i

    if timeout == 0
      response.status = 500
      response.body = 'Header "x-open-runtimes-timeout" must be an integer greater than 0.'
      return
    end

    safe_timeout = timeout
  end

  secret = request.env['HTTP_X_OPEN_RUNTIMES_SECRET'] || ''
  server_secret = Config::SECRET

  if !(server_secret.empty?) && secret != server_secret
    response.status = 500
    response.body = 'Unauthorized. Provide correct "x-open-runtimes-secret" header.'
    return
  end

  request.body.rewind

  host = request.host

  scheme = request.scheme || 'http'
  default_port = scheme === 'https' ? 443 : 80
  port = request.port || default_port
  path = request.path
  query = {}
  query_string = request.query_string || ''

  if query_string.start_with?("?")
    query_string = query_string[1..-1]
  end

  url = scheme + "://" + host

  if port != default_port
    url += ':' + port.to_s
  end

  url += path

  unless query_string.empty?
    url += "?" + query_string

    query_string.split('&') do |param|
      pair = param.split('=', 2)

      if pair[0] != nil && !(pair[0].empty?)
        query[pair[0]] = pair[1]
      end
    end
  end

  unless request.env['CONTENT_LENGTH'].nil?
    headers['content-length'] = request.env['CONTENT_LENGTH']
  end

  max_size = 20 * 1024 * 1024

  content_length = request.env['CONTENT_LENGTH']
  if content_length.nil?
    content_length = headers['content-length']
  end

  if !(content_length.nil?) && content_length.to_i > max_size
    raise 'Request body size exceeds the size limit.'
  end

  body_binary = request.body.read
  # Leave the body readable again through context.req.raw
  request.body.rewind

  if body_binary.length > max_size
    raise 'Request body size exceeds the size limit.'
  end

  method = request.request_method
  headers = {}

  unless request.env['CONTENT_TYPE'].nil?
    headers['content-type'] = request.env['CONTENT_TYPE']
  end

  unless request.env['CONTENT_LENGTH'].nil?
    headers['content-length'] = request.env['CONTENT_LENGTH']
  end

  request.env.each do |header, value|
    if header.start_with?('HTTP_')
      header = header[5..-1].gsub("_", "-").downcase

      unless header.start_with?('x-open-runtimes-')
        headers[header] = value
      end
    end
  end

  Config::HEADERS.each do |key, value|
    headers[key.downcase] = value.to_s
  end

  context_req = RuntimeRequest.new(url, method, scheme, host, port, path, query, query_string, headers,
                                   body_binary, request)
  context_res = RuntimeResponse.new
  context = RuntimeContext.new(context_req, context_res, logger)

  output = nil
  user_function_loaded = false

  entrypoint = Config::ENTRYPOINT
  entrypoint_file_path = USER_CODE_PATH + '/' + entrypoint

  # Guard: Check file exists
  unless File.exist?(entrypoint_file_path)
    context.error("Failed to load entrypoint, file #{entrypoint} does not exist.")
    output = context.res.text('', 503, {})
  end

  # Guard: Try to load module
  if output.nil?
    begin
      load(entrypoint_file_path)

      # defined?(main) is nil when the entrypoint never defined a main method
      # (defined?(main = ()) always returned "assignment", making this guard
      # unreachable)
      unless defined?(main)
        raise NameError, "Function signature invalid. Did you forget to export a 'main' function?"
      end

      user_function_loaded = true
    rescue SyntaxError => e
      context.error("Syntax error in #{e.message}")
      output = context.res.text('', 503, {})
    rescue LoadError => e
      context.error("Failed to load file: #{e.message}")
      output = context.res.text('', 503, {})
    rescue NameError => e
      context.error(e.message.to_s)
      output = context.res.text('', 503, {})
    rescue StandardError => e
      context.error("Failed to load module: #{e.message}")
      output = context.res.text('', 503, {})
    end
  end

  # Execute user function
  if output.nil? && user_function_loaded
    begin
      logger.override_native_logs

      unless safe_timeout.nil?
        deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + safe_timeout
        results = execute(safe_timeout, context)
        executed = results[0]
        output = results[1]

        unless executed
          context.error('Execution timed out.')
          output = context.res.text('', 500, {})
        end
      else
        output = main(context)
      end

      # Pull the first chunk before the status is sent, so a source that fails early gets the error response
      unless output.nil? || output['stream'].nil?
        output['stream'] = output['stream'].to_enum
        remaining = [deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC), 0.001].max unless deadline.nil?

        begin
          Timeout.timeout(remaining) { output['stream'].peek }
        rescue StopIteration
          # An empty source answers with an empty body
        rescue Timeout::Error
          raise if deadline.nil? || Process.clock_gettime(Process::CLOCK_MONOTONIC) < deadline

          context.error('Execution timed out.')
          output = context.res.text('', 500, {})
        end
      end
    rescue StandardError => e
      message = ""
      message += e.full_message
      message += "\n"
      message += e.backtrace.join("\n")

      context.error(message)
      output = context.res.text('', 500, {})
    ensure
      logger.revert_native_logs
    end
  end

  if output.nil?
    context.error('Return statement missing. return context.res.empty() if no response is expected.')
    output = context.res.text('', 500, {})
  end

  output['body'] = '' if output['body'].nil?
  output['statusCode'] = 200 if output['statusCode'].nil?
  output['headers'] = {} if output['headers'].nil?

  output['headers'].each do |header, value|
    header_str = header.to_s.downcase

    unless header_str.start_with?('x-open-runtimes-')
      response.headers[header_str] = value
    end
  end

  response.headers['x-open-runtimes-log-id'] = logger.id

  response.headers['content-type'] = 'text/plain' if response.headers['content-type'].nil?
  response.headers['content-type'] = response.headers['content-type'].downcase

  is_multipart = response.headers['content-type'].start_with?('multipart/')
  has_charset = response.headers['content-type'].include?('charset=')
  unless is_multipart || has_charset
    response.headers['content-type'] += '; charset=utf-8'
  end

  response.status = output['statusCode']

  unless output['stream'].nil?
    body = Enumerator.new do |out|
      # Puma corks the socket, which holds each chunk back for up to 200ms
      request.env['puma.socket'].setsockopt(Socket::IPPROTO_TCP, Socket::TCP_CORK, 0)

      begin
        # The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
        loop do
          remaining = [deadline - Process.clock_gettime(Process::CLOCK_MONOTONIC), 0.001].max unless deadline.nil?
          chunk = Timeout.timeout(remaining) do
            next_chunk = output['stream'].next.to_s
            out << next_chunk unless next_chunk.empty?
            next_chunk
          end
          # Sending nothing must not reset the timeout
          next if chunk.empty?

          deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + safe_timeout unless deadline.nil?
        end
      rescue Puma::ConnectionError
        raise
      rescue StandardError => e
        if !deadline.nil? && Process.clock_gettime(Process::CLOCK_MONOTONIC) >= deadline
          context.error('Execution timed out.')
        else
          context.error(e.full_message + "\n" + e.backtrace.join("\n"))
        end
        raise Puma::ConnectionError
      ensure
        logger.end
      end
    end

    # HEAD, 204 and 304 responses close the body without iterating it
    response.body = Rack::BodyProxy.new(body) { logger.end }
    return response
  end

  logger.end
  response.body = output['body']
  response
end

def handle(request, response)
  logger = RuntimeLogger.new(request.env['HTTP_X_OPEN_RUNTIMES_LOGGING'], request.env['HTTP_X_OPEN_RUNTIMES_LOG_ID'])
  begin
    action(request, response, logger)
    response
  rescue StandardError => e
    message = ""
    message += e.full_message
    message += "\n"
    message += e.backtrace.join("\n")

    logger.write([message], RuntimeLogger::TYPE_ERROR)
    logger.end

    response.headers['x-open-runtimes-log-id'] = logger.id
    response.headers['content-type'] = 'text/plain'
    response.status = 500
    response.body = ''
    response
  end
end

before do
  if request.path == '/__opr/health'
    headers['content-type'] = 'text/plain'
    halt 200, "OK"
  end
  if request.path == '/__opr/timings'
    timings = File.read('/mnt/telemetry/timings.txt')
    headers['content-type'] = 'text/plain; charset=utf-8'
    halt 200, timings
  end
end

get '*' do
  handle(request, response)
end

post '*' do
  handle(request, response)
end

put '*' do
  handle(request, response)
end

patch '*' do
  handle(request, response)
end

delete '*' do
  handle(request, response)
end

options '*' do
  handle(request, response)
end

error do
  status 500

  if ENV.key?('sinatra.error')
    ENV['sinatra.error'].message.to_json
  end
end

puts "HTTP server successfully started!"
