package handler

import (
	"crypto/md5"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"strings"
	"time"

	"github.com/go-resty/resty/v2"
	"github.com/open-runtimes/types-for-go/v4/openruntimes"
)

func Main(Context openruntimes.Context) openruntimes.Response {
	action := Context.Req.Headers["x-action"]

	switch a := action; a {
	case "plaintextResponse":
		return Context.Res.Text("Hello World 👋")
	case "jsonResponse":
		return Context.Res.Json(map[string]interface{}{
			"json":    true,
			"message": "Developers are awesome.",
		})
	case "customCharsetResponse":
		return Context.Res.Text("ÅÆ", Context.Res.WithHeaders(map[string]string{
			"content-type": "text/plain; charset=iso-8859-1",
		}))
	case "uppercaseCharsetResponse":
		return Context.Res.Text("ÅÆ", Context.Res.WithHeaders(map[string]string{
			"content-type": "TEXT/PLAIN",
		}))
	case "multipartResponse":
		return Context.Res.Text(`--12345
Content-Disposition: form-data; name="partOne"

Why just have one part?
--12345
Content-Disposition: form-data; name="partTwo"

When you can have two!
--12345--`, Context.Res.WithHeaders(map[string]string{
			"content-type": "multipart/form-data; boundary=12345",
		}))
	case "redirectResponse":
		return Context.Res.Redirect("https://github.com/", Context.Res.WithStatusCode(301))
	case "emptyResponse":
		return Context.Res.Empty()
	case "noResponse":
		Context.Res.Text("This should be ignored, as it is not returned.")

		// Simulate test data. Return nessessary in Golang
		Context.Error("Return statement missing. return context.getRes().empty() if no response is expected.")
		return Context.Res.Text("", Context.Res.WithStatusCode(500))
	case "doubleResponse":
		Context.Res.Text("This should be ignored.")
		return Context.Res.Text("This should be returned.")
	case "enforcedHeaders":
		return Context.Res.Json(map[string]interface{}{
			"x-custom":               Context.Req.Headers["x-custom"],
			"x-custom-uppercase":     Context.Req.Headers["x-custom-uppercase"],
			"x-open-runtimes-custom": Context.Req.Headers["x-open-runtimes-custom"],
		})
	case "headersResponse":
		secondHeader, ok := Context.Req.Headers["x-open-runtimes-custom-in-header"]
		if !ok {
			secondHeader = "missing"
		}

		cookie, ok := Context.Req.Headers["cookie"]
		if !ok {
			cookie = "missing"
		}

		return Context.Res.Text("OK", Context.Res.WithHeaders(map[string]string{
			"first-header":                      "first-value",
			"second-header":                     secondHeader,
			"cookie":                            cookie,
			"x-open-runtimes-custom-out-header": "third-value",
		}))
	case "statusResponse":
		return Context.Res.Text("FAIL", Context.Res.WithStatusCode(404))
	case "requestMethod":
		return Context.Res.Text(Context.Req.Method)
	case "requestUrl":
		return Context.Res.Json(map[string]interface{}{
			"url":         Context.Req.Url,
			"port":        Context.Req.Port,
			"path":        Context.Req.Path,
			"query":       Context.Req.Query,
			"queryString": Context.Req.QueryString,
			"scheme":      Context.Req.Scheme,
			"host":        Context.Req.Host,
		})
	case "rawRequest":
		raw := Context.Req.Raw
		rawBody, err := io.ReadAll(raw.Body)
		if err != nil {
			return Context.Res.Text(err.Error(), Context.Res.WithStatusCode(500))
		}
		return Context.Res.Json(map[string]interface{}{
			"method":        raw.Method,
			"path":          raw.URL.Path,
			"bodyText":      string(rawBody),
			"controlHeader": raw.Header.Get("x-open-runtimes-custom-header"),
		})
	case "rawRequestContentType":
		return Context.Res.Text(Context.Req.Raw.Header.Get("Content-Type"))
	case "requestHeaders":
		return Context.Res.Json(Context.Req.Headers)
	case "requestBodyText":
		return Context.Res.Text(Context.Req.BodyText())
	case "requestBodyJson":
		var bodyJson map[string]interface{}
		err := Context.Req.BodyJson(&bodyJson)

		if err != nil {
			Context.Error("Cannot parse JSON body")
			return Context.Res.Text("", Context.Res.WithStatusCode(500))
		}

		return Context.Res.Json(bodyJson)
	case "requestBodyBinary":
		return Context.Res.Binary(Context.Req.BodyBinary())
	case "requestBodyTextAuto":
		return Context.Res.Text(Context.Req.BodyText())
	case "requestBodyJsonAuto":
		return Context.Res.Json(Context.Req.Body().(map[string]interface{}))
	case "binaryResponse1":
		bytes := []byte{0, 10, 255}
		return Context.Res.Binary(bytes) // []byte
	case "binaryResponse2":
		bytes := []byte{0, 20, 255}
		return Context.Res.Binary(bytes) // Just a filler
	case "binaryResponse3":
		bytes := []byte{0, 30, 255}
		return Context.Res.Binary(bytes) // Just a filler
	case "binaryResponse4":
		bytes := []byte{0, 40, 255}
		return Context.Res.Binary(bytes) // Just a filler
	case "binaryResponse5":
		bytes := []byte{0, 50, 255}
		return Context.Res.Binary(bytes) // Just a filler
	case "streamResponse":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			Context.Log("Stream log.")
			if !yield([]byte("first\n"), nil) {
				return
			}
			time.Sleep(time.Second)
			if !yield([]byte("second\n"), nil) {
				return
			}
			time.Sleep(time.Second)
			yield([]byte("third\n"), nil)
		}, Context.Res.WithStatusCode(201), Context.Res.WithHeaders(map[string]string{"x-stream": "yes"}))
	case "streamException":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			if !yield([]byte("first\n"), nil) {
				return
			}
			yield(nil, errors.New("Stream failed"))
		})
	case "streamTimeout":
		time.Sleep(time.Second)
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			if !yield([]byte("first\n"), nil) {
				return
			}
			time.Sleep(5 * time.Second)
			yield([]byte("second\n"), nil)
		})
	case "streamActive":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			for i := 0; i < 8; i++ {
				if !yield([]byte("tick\n"), nil) {
					return
				}
				time.Sleep(500 * time.Millisecond)
			}
		})
	case "streamEmpty":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {}, Context.Res.WithStatusCode(200))
	case "streamSingle":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			yield([]byte("only\n"), nil)
		})
	case "streamLong":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			for i := 0; i < 10000; i++ {
				if !yield([]byte(fmt.Sprintf("chunk-%d\n", i)), nil) {
					return
				}
			}
		})
	case "streamBinary":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			low := make([]byte, 128)
			high := make([]byte, 128)
			for i := 0; i < 128; i++ {
				low[i] = byte(i)
				high[i] = byte(i + 128)
			}
			if !yield(low, nil) {
				return
			}
			yield(high, nil)
		})
	case "streamJson":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			for n := 1; n <= 3; n++ {
				if n > 1 {
					time.Sleep(100 * time.Millisecond)
				}
				line, _ := json.Marshal(map[string]int{"n": n})
				if !yield(append(line, '\n'), nil) {
					return
				}
			}
		}, Context.Res.WithHeaders(map[string]string{"content-type": "application/x-ndjson"}))
	case "streamErrorStart":
		return Context.Res.SendStream(func(yield func([]byte, error) bool) {
			yield(nil, errors.New("Stream failed early"))
		})
	case "envVars":
		var emptyVar *string
		varValue := os.Getenv("NOT_DEFINED_VAR")
		if varValue != "" {
			emptyVar = &varValue
		}

		return Context.Res.Json(map[string]interface{}{
			"var":      os.Getenv("CUSTOM_ENV_VAR"),
			"emptyVar": emptyVar,
		})
	case "logs":
		fmt.Println("Native log")
		fmt.Fprintln(os.Stderr, "Native error")
		Context.Log(errors.New("Debug log"))
		Context.Error("Error log")

		Context.Log("Log+With+Plus+Symbol")

		Context.Log(42)
		Context.Log(4.2)
		Context.Log(true)

		Context.Log(map[string]string{"objectKey": "objectValue"})
		Context.Log([]string{"arrayValue"})

		Context.Log(strings.Repeat("A", 9000))
		Context.Error(strings.Repeat("B", 9000))

		return Context.Res.Text("")
	case "library":
		client := resty.New()
		resp, errResponse := client.R().
			SetHeader("Accept", "application/json").
			Get("https://dummyjson.com/todos/" + Context.Req.BodyText())

		if errResponse != nil {
			Context.Error(errResponse)
			return Context.Res.Text("", Context.Res.WithStatusCode(500))
		}

		body := resp.String()

		type TodoObject struct {
			UserId    int    `json:"userId"`
			Id        int    `json:"id"`
			Todo      string `json:"todo"`
			Completed bool   `json:"completed"`
		}

		var todo TodoObject
		errJson := json.Unmarshal([]byte(body), &todo)

		if errJson != nil {
			Context.Error(errJson)
			return Context.Res.Text("", Context.Res.WithStatusCode(500))
		}

		return Context.Res.Json(map[string]interface{}{
			"todo": todo,
		})
	case "timeout":
		Context.Log("Timeout start.")

		time.Sleep(3 * time.Second)

		Context.Log("Timeout end.")

		return Context.Res.Text("Successful response.")
	case "deprecatedMethods":
		return Context.Res.Send(Context.Req.BodyRaw())
	case "deprecatedMethodsUntypedBody":
		return Context.Res.Send("50") // Send only supported String
	case "binaryResponseLarge":
		hashBinary := md5.Sum(Context.Req.BodyBinary())
		hashHex := hex.EncodeToString(hashBinary[:])
		return Context.Res.Text(hashHex, Context.Res.WithHeaders(map[string]string{
			"x-method": Context.Req.Method,
		}))
	case "spreadOperatorLogs":
		engine := "open-runtimes"
		Context.Log("engine:", engine)
		Context.Error("engine:", engine)
		return Context.Res.Text("OK")
	case "errorTest":
		Context.Log("Before error...")
		panic("Error!")
		return Context.Res.Text("This should never be reached")
	default:
		Context.Error("Unknown action in tests.go")
		return Context.Res.Text("", Context.Res.WithStatusCode(500))
	}
}
