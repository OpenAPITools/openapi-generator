package openapi

import (
	"context"
	"io"
	"net/http"
	"net/http/httptest"
	"os"
	"reflect"
	"strings"
	"testing"
	"time"
)

func TestJSONResponseHeaderValues(t *testing.T) {
	tests := []struct {
		name             string
		headers          http.Header
		present, wantErr bool
		path             string
	}{
		{"valid", http.Header{"X-Json-Result": {`{"path":"/a,b","size":3}`}}, true, false, "/a,b"},
		{"case insensitive unicode", http.Header{"x-json-result": {`{"path":"/\u00e9\ud83d\ude00","size":3}`}}, true, false, "/é😀"},
		{"required absent", http.Header{}, false, true, ""},
		{"invalid JSON", http.Header{"X-Json-Result": {`{`}}, true, true, ""},
		{"empty", http.Header{"X-Json-Result": {``}}, true, true, ""},
		{"wrong type", http.Header{"X-Json-Result": {`"text"`}}, true, true, ""},
		{"model validation", http.Header{"X-Json-Result": {`{"path":"/x"}`}}, true, true, ""},
		{"non nullable null", http.Header{"X-Json-Result": {`null`}}, true, true, ""},
		{"repeated", http.Header{"X-Json-Result": {`{}`, `{}`}}, true, true, ""},
		{"repeated casing", http.Header{"X-Json-Result": {`{}`}, "x-json-result": {`{}`}}, true, true, ""},
		{"no values", http.Header{"X-Json-Result": {}}, true, true, ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			original := tt.headers.Clone()
			body := io.NopCloser(strings.NewReader("untouched"))
			response := &http.Response{StatusCode: 200, Header: tt.headers, Body: body}
			value, present, err := ParseDownloadFileXJsonResult200Header(response)
			if present != tt.present || (err != nil) != tt.wantErr {
				t.Fatalf("value=%v present=%v err=%v", value, present, err)
			}
			if !tt.wantErr && (value == nil || value.GetPath() != tt.path || value.GetSize() != 3) {
				t.Fatalf("value = %#v", value)
			}
			if response.Body != body || !reflect.DeepEqual(response.Header, original) {
				t.Fatal("response was modified")
			}
			got, _ := io.ReadAll(response.Body)
			if string(got) != "untouched" {
				t.Fatalf("body = %q", got)
			}
		})
	}
	if _, _, err := ParseDownloadFileXJsonResult200Header(nil); err == nil {
		t.Fatal("nil response must return an error")
	}
}

func TestJSONResponseHeaderPercent(t *testing.T) {
	for _, response := range []*http.Response{
		nil,
		{StatusCode: 200},
		{StatusCode: 200, Header: http.Header{"X-%s": {"null"}}},
	} {
		if _, _, err := ParseDownloadFileXSHeader(response); err == nil || !strings.Contains(err.Error(), "X-%s") {
			t.Errorf("expected literal header name in error, got %v", err)
		}
	}
}

func TestJSONResponseHeaderOptionalAndNullable(t *testing.T) {
	response := &http.Response{StatusCode: 200, Header: http.Header{}}
	if value, present, err := ParseDownloadFileXVendorResultHeader(response); value != nil || present || err != nil {
		t.Fatalf("absent optional header: %v, %v, %v", value, present, err)
	}
	if value, present, err := ParseDownloadFileXNullableHeader(response); value != nil || present || err != nil {
		t.Fatalf("absent nullable header: %v, %v, %v", value, present, err)
	}
	response.Header.Set("X-Nullable", "null")
	if value, present, err := ParseDownloadFileXNullableHeader(response); value != nil || !present || err != nil {
		t.Fatalf("present null: %v, %v, %v", value, present, err)
	}
	response.Header.Set("X-Nullable", `"hello"`)
	if value, present, err := ParseDownloadFileXNullableHeader(response); value == nil || *value != "hello" || !present || err != nil {
		t.Fatalf("present string: %v, %v, %v", value, present, err)
	}
	response.Header.Set("X-Vendor-Result", `{"path":"/vendor","size":1}`)
	if value, present, err := ParseDownloadFileXVendorResultHeader(response); value == nil || value.GetPath() != "/vendor" || !present || err != nil {
		t.Fatalf("vendor JSON: %v, %v, %v", value, present, err)
	}
	response.Header.Set("X-When", `"2026-01-02T03:04:05Z"`)
	value, present, err := ParseDownloadFileXWhenHeader(response)
	if value == nil || !value.Equal(time.Date(2026, 1, 2, 3, 4, 5, 0, time.UTC)) || !present || err != nil {
		t.Fatalf("date-time: %v, %v, %v", value, present, err)
	}
}

func TestJSONResponseHeaderOneOf(t *testing.T) {
	response := &http.Response{StatusCode: 200, Header: http.Header{"X-Choice": {"42"}}}
	if v, ok, err := ParseDownloadFileXChoiceHeader(response); err != nil || !ok || v == nil || v.Int32 == nil || *v.Int32 != 42 {
		t.Fatalf("oneOf integer: %v, %v, %v", v, ok, err)
	}
	for _, invalid := range []string{"true", "null"} {
		response.Header.Set("X-Choice", invalid)
		if _, ok, err := ParseDownloadFileXChoiceHeader(response); !ok || err == nil {
			t.Fatalf("oneOf must reject %s", invalid)
		}
	}
}

func TestJSONResponseHeaderStatus(t *testing.T) {
	response := &http.Response{StatusCode: 404, Header: http.Header{"X-Json-Result": {`"missing"`}}}
	value, present, err := ParseDownloadFileXJsonResult404Header(response)
	if value == nil || *value != "missing" || !present || err != nil {
		t.Fatalf("404 string: %v, %v, %v", value, present, err)
	}
	if _, _, err := ParseDownloadFileXJsonResult200Header(response); err == nil {
		t.Fatal("must not select the 200 model for a 404 response")
	}
	response.StatusCode = 201
	response.Header.Set("X-Json-Result", "5")
	if value, present, err := ParseDownloadFileXJsonResult2XXHeader(response); value == nil || *value != 5 || !present || err != nil {
		t.Fatalf("range: %v, %v, %v", value, present, err)
	}
	response.StatusCode = 200
	if _, _, err := ParseDownloadFileXJsonResult2XXHeader(response); err == nil {
		t.Fatal("exact status must take precedence over range")
	}
	response.StatusCode = 500
	response.Header.Set("X-Json-Result", "true")
	if value, present, err := ParseDownloadFileXJsonResultDefaultHeader(response); value == nil || !*value || !present || err != nil {
		t.Fatalf("default: %v, %v, %v", value, present, err)
	}
	for _, code := range []int{200, 201, 404} {
		response.StatusCode = code
		if _, _, err := ParseDownloadFileXJsonResultDefaultHeader(response); err == nil {
			t.Fatalf("default must not override declared status %d", code)
		}
	}
}

func TestJSONResponseHeaderHTTP(t *testing.T) {
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("X-Json-Result", `{"path":"/\u00e9\ud83d\ude00","size":3}`)
		w.Header().Add("X-Plain", "one")
		w.Header().Add("X-Plain", "two")
		if r.URL.Path == "/metadata" {
			w.WriteHeader(http.StatusNoContent)
			return
		}
		w.Header().Set("Content-Type", "application/octet-stream")
		_, _ = w.Write([]byte{0, 1, 255})
	}))
	defer server.Close()
	cfg := NewConfiguration()
	cfg.Servers = ServerConfigurations{{URL: server.URL}}
	client := NewAPIClient(cfg)
	file, response, err := client.DefaultAPI.DownloadFile(context.Background()).Execute()
	if err != nil {
		t.Fatal(err)
	}
	defer response.Body.Close()
	defer file.Close()
	defer os.Remove(file.Name())
	metadata, present, err := ParseDownloadFileXJsonResult200Header(response)
	if metadata == nil || metadata.GetPath() != "/é😀" || !present || err != nil {
		t.Fatalf("binary headers: %v, %v, %v", metadata, present, err)
	}
	payload, err := io.ReadAll(file)
	if err != nil || !reflect.DeepEqual(payload, []byte{0, 1, 255}) {
		t.Fatalf("binary body: %v, %v", payload, err)
	}
	if got := response.Header.Values("X-Plain"); !reflect.DeepEqual(got, []string{"one", "two"}) {
		t.Fatalf("ordinary raw headers = %v", got)
	}
	response, err = client.DefaultAPI.GetMetadata(context.Background()).Execute()
	if err != nil {
		t.Fatal(err)
	}
	defer response.Body.Close()
	metadata, present, err = ParseGetMetadataXJsonResultHeader(response)
	if metadata == nil || !present || err != nil {
		t.Fatalf("204 headers: %v, %v, %v", metadata, present, err)
	}
	body, err := io.ReadAll(response.Body)
	if err != nil || len(body) != 0 {
		t.Fatalf("204 body: %q, %v", body, err)
	}
}

func TestJSONResponseHeaderNames(t *testing.T) {
	response := &http.Response{StatusCode: 200, Header: http.Header{"X_Json_Result": {`"distinct"`}}}
	value, present, err := ParseDownloadFileXJsonResult200Header2(response)
	if value == nil || *value != "distinct" || !present || err != nil {
		t.Fatalf("sanitized name collision: %v, %v, %v", value, present, err)
	}
}
