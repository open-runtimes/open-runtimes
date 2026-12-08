package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net"
	"net/http"
	"net/url"
	"openruntimes/handler"
	"os"
	"os/signal"
	"strconv"
	"strings"
	"syscall"
	"time"

	"github.com/open-runtimes/types-for-go/v4/openruntimes"
)

var config = struct {
	secret  string
	headers map[string]string
}{
	secret:  os.Getenv("OPEN_RUNTIMES_SECRET"),
	headers: loadHeaders(),
}

func loadHeaders() map[string]string {
	headers := map[string]string{}

	var parsed map[string]interface{}
	if err := json.Unmarshal([]byte(os.Getenv("OPEN_RUNTIMES_HEADERS")), &parsed); err != nil {
		return headers
	}

	for key, value := range parsed {
		valueString := ""
		switch v := value.(type) {
		default:
			valueString = fmt.Sprintf("%#v", value)
		case string:
			valueString = v
		}

		headers[strings.ToLower(key)] = valueString
	}

	return headers
}

func action(w http.ResponseWriter, r *http.Request, logger openruntimes.Logger) error {
	timeout := r.Header.Get("x-open-runtimes-timeout")

	var safeTimeout int

	if timeout != "" {
		safeTimeoutInteger, err := strconv.Atoi(timeout)

		if err != nil {
			w.WriteHeader(http.StatusInternalServerError)
			w.Header().Set("content-type", "text/plain")
			w.Write([]byte("Header \"x-open-runtimes-timeout\" must be an integer greater than 0."))
			return nil
		}

		safeTimeout = safeTimeoutInteger
	}

	secret := r.Header.Get("x-open-runtimes-secret")

	if config.secret != "" && secret != config.secret {
		w.WriteHeader(http.StatusInternalServerError)
		w.Header().Set("content-type", "text/plain")
		w.Write([]byte("Unauthorized. Provide correct \"x-open-runtimes-secret\" header."))
		return nil
	}

	bodyBytes, err := io.ReadAll(r.Body)

	if err != nil {
		return errors.New("Could not parse body into a string.")
	}

	headers := map[string]string{}
	for key, value := range r.Header {
		key = strings.ToLower(key)

		// Copy the value instead of lowercasing r.Header in place, so
		// context.Req.Raw keeps the original (multipart boundaries are
		// case-sensitive).
		headerValue := value[0]
		if key == "content-type" {
			headerValue = strings.ToLower(headerValue)
		}

		if strings.HasPrefix(key, "x-open-runtimes-") == false {
			headers[key] = headerValue
		}
	}

	for key, value := range config.headers {
		headers[key] = value
	}

	method := r.Method

	scheme := "http"
	schemeHeader := r.Header.Get("x-forwarded-proto")
	if schemeHeader != "" {
		scheme = schemeHeader
	}

	defaultPort := 80
	if scheme == "https" {
		defaultPort = 443
	}

	var host string
	var port int

	hostHeader := r.Host

	if strings.Contains(hostHeader, ":") {
		chunks := strings.SplitN(hostHeader, ":", 2)
		host = chunks[0]
		parsedPort, err := strconv.Atoi(chunks[1])

		if err != nil {
			return errors.New("Host header could not be parsed into host and port.")
		}

		port = parsedPort
	} else {
		host = hostHeader
		port = defaultPort
	}

	path := r.URL.Path

	queryString := r.URL.RawQuery

	queryValues, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil {
		return errors.New("Could not parse url params.")
	}

	query := map[string]string{}
	for key, value := range queryValues {
		query[key] = value[0]
	}

	portInUrl := ""
	if port != defaultPort {
		portString := strconv.Itoa(port)
		portInUrl = ":" + string(portString)
	}

	queryStringInUrl := ""
	if queryString != "" {
		queryStringInUrl = "?" + queryString
	}

	requestUrl := scheme + "://" + host + portInUrl + path + queryStringInUrl

	context := openruntimes.NewContext(logger)

	context.Req = openruntimes.ContextRequest{
		Headers:     headers,
		Method:      method,
		Url:         requestUrl,
		Scheme:      scheme,
		Host:        host,
		Port:        port,
		Path:        path,
		QueryString: queryString,
		Query:       query,
	}

	context.Res = openruntimes.ContextResponse{}

	context.Req.SetBodyBinary(bodyBytes)

	// The original body was consumed above; make it readable again through
	// context.Req.Raw.
	r.Body = io.NopCloser(bytes.NewReader(bodyBytes))
	context.Req.Raw = r

	output := openruntimes.Response{
		StatusCode: 500,
		Body:       []byte{},
		Headers:    map[string]string{},
	}

	actionPromise := func(ch chan openruntimes.Response) {
		defer func() {
			if r := recover(); r != nil {
				context.Error(fmt.Sprintf("%v", r))
				ch <- context.Res.Text("", context.Res.WithStatusCode(500))
			}
		}()
		ch <- handler.Main(context)
	}

	outputChan := make(chan openruntimes.Response, 1)

	logger.OverrideNativeLogs()

	var deadline <-chan time.Time
	if safeTimeout != 0 {
		deadline = time.After(time.Duration(safeTimeout) * time.Second)
	}

	go actionPromise(outputChan)

	select {
	case output = <-outputChan:
	case <-deadline:
		context.Error("Execution timed out.")
		output = context.Res.Text("", context.Res.WithStatusCode(500))
	}

	logger.RevertNativeLogs()

	chunks := make(chan []byte)
	done := make(chan struct{})
	var sourceErr error
	var first []byte
	started := false

	if output.Stream != nil {
		stream := output.Stream
		go func() {
			defer func() {
				if r := recover(); r != nil {
					sourceErr = fmt.Errorf("%v", r)
				}
				close(chunks)
			}()

			for chunk, err := range stream {
				if err != nil {
					sourceErr = err
					return
				}

				select {
				// The source may reuse the slice once yield returns.
				case chunks <- bytes.Clone(chunk):
				case <-done:
					return
				}
			}
		}()

		// Pull the first chunk before the status so early failures act like main.
		select {
		case first, started = <-chunks:
			if !started && sourceErr != nil {
				context.Error(sourceErr.Error())
				output = context.Res.Text("", context.Res.WithStatusCode(500))
			}
		case <-deadline:
			close(done)
			context.Error("Execution timed out.")
			output = context.Res.Text("", context.Res.WithStatusCode(500))
		case <-r.Context().Done():
		}
	}

	if output.StatusCode == 0 {
		output.StatusCode = 200
	}

	if output.Headers == nil {
		output.Headers = map[string]string{}
	}

	outputHeaders := map[string]string{}
	for key, value := range output.Headers {
		key = strings.ToLower(key)

		if strings.HasPrefix(key, "x-open-runtimes-") == false {
			outputHeaders[key] = value
		}
	}

	var contentTypeValue string

	if value, exists := outputHeaders["content-type"]; exists {
		contentTypeValue = value
	} else {
		contentTypeValue = "text/plain"
	}

	contentTypeValue = strings.ToLower(contentTypeValue)

	if strings.HasPrefix(contentTypeValue, "multipart/") == false && strings.Contains(contentTypeValue, "charset=") == false {
		outputHeaders["content-type"] = contentTypeValue + "; charset=utf-8"
	}

	if output.Stream != nil {
		delete(outputHeaders, "content-length")

		w.Header().Set("x-open-runtimes-log-id", logger.Id)
		for key, value := range outputHeaders {
			w.Header().Set(key, value)
		}

		w.WriteHeader(output.StatusCode)

		var failure error
		controller := http.NewResponseController(w)

		if started {
			w.Write(first)
			controller.Flush()
		}

		// The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
		var silence <-chan time.Time
		var idle *time.Timer
		var deadline time.Time
		if safeTimeout != 0 {
			deadline = time.Now().Add(time.Duration(safeTimeout) * time.Second)
			idle = time.NewTimer(time.Duration(safeTimeout) * time.Second)
			defer idle.Stop()
			silence = idle.C
		}

	write:
		for {
			select {
			case chunk, ok := <-chunks:
				if !ok {
					failure = sourceErr
					break write
				}

				w.Write(chunk)
				if controller.Flush() != nil {
					break write
				}
				// Sending nothing must not reset the timeout
				if idle != nil && len(chunk) > 0 {
					// A write that outlasted the silence must not earn a fresh one
					if time.Now().After(deadline) {
						failure = errors.New("Execution timed out.")
						break write
					}
					deadline = time.Now().Add(time.Duration(safeTimeout) * time.Second)
					idle.Reset(time.Duration(safeTimeout) * time.Second)
				}
			case <-silence:
				failure = errors.New("Execution timed out.")
				break write
			case <-r.Context().Done():
				break write
			}
		}
		close(done)

		if failure != nil {
			context.Error(failure.Error())
		}

		logger.End()

		if failure != nil {
			panic(http.ErrAbortHandler)
		}

		return nil
	}

	logger.End()
	w.Header().Set("x-open-runtimes-log-id", logger.Id)

	for key, value := range outputHeaders {
		w.Header().Set(key, value)
	}

	w.WriteHeader(output.StatusCode)
	w.Write(output.Body)

	return nil
}

func main() {
	handler := func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Path == "/__opr/health" {
			w.WriteHeader(http.StatusOK)
			w.Header().Set("content-type", "text/plain")
			w.Write([]byte("OK"))
			return
		}
		if r.URL.Path == "/__opr/timings" {
			timings, err := os.ReadFile("/mnt/telemetry/timings.txt")
			if err != nil {
				w.WriteHeader(http.StatusInternalServerError)
				return
			}
			w.Header().Set("content-type", "text/plain; charset=utf-8")
			w.WriteHeader(http.StatusOK)
			w.Write(timings)
			return
		}

		logging := r.Header.Get("x-open-runtimes-logging")
		logId := r.Header.Get("x-open-runtimes-log-id")

		logger, loggerErr := openruntimes.NewLogger(logging, logId)

		if loggerErr != nil {
			logger.Write([]interface{}{
				loggerErr.Error(),
			}, openruntimes.LOGGER_TYPE_ERROR, false)

			logger.End()

			w.WriteHeader(http.StatusInternalServerError)
			w.Header().Set("x-open-runtimes-log-id", logger.Id)
			w.Header().Set("content-type", "text/plain")
			w.Write([]byte{})
			return
		}

		err := action(w, r, logger)

		if err != nil {
			logger.Write([]interface{}{
				err.Error(),
			}, openruntimes.LOGGER_TYPE_ERROR, false)

			logger.End()

			w.WriteHeader(http.StatusInternalServerError)
			w.Header().Set("x-open-runtimes-log-id", logger.Id)
			w.Header().Set("content-type", "text/plain")
			w.Write([]byte{})
		}
	}

	listener, err := net.Listen("tcp", ":3000")
	if err != nil {
		panic(err)
	}

	fmt.Println("HTTP server successfully started!")

	server := &http.Server{Handler: http.MaxBytesHandler(http.HandlerFunc(handler), 20*1024*1024)}
	signals := make(chan os.Signal, 1)
	signal.Notify(signals, syscall.SIGTERM, os.Interrupt)
	defer signal.Stop(signals)
	drained := make(chan struct{})
	go func() {
		<-signals
		// The container manager bounds shutdown, including blocked user code.
		if err := server.Shutdown(context.Background()); err != nil {
			fmt.Fprintln(os.Stderr, err)
		}
		close(drained)
	}()
	err = server.Serve(listener)
	if err != nil && !errors.Is(err, http.ErrServerClosed) {
		panic(err)
	}
	<-drained
}
