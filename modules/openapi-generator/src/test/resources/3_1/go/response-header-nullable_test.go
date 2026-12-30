package openapi

import (
	"net/http"
	"testing"
)

func TestJSONResponseHeaderNullableStrings(t *testing.T) {
	for name, parse := range map[string]func(*http.Response) (*string, bool, error){
		"X-Any":   ParseReadXAnyHeader,
		"X-Types": ParseReadXTypesHeader,
		"X-Alias": ParseReadXAliasHeader,
	} {
		response := &http.Response{StatusCode: 200, Header: http.Header{name: {"null"}}}
		if v, ok, err := parse(response); err != nil || !ok || v != nil {
			t.Errorf("%s null: %v, %v, %v", name, v, ok, err)
		}
		response.Header.Set(name, `"abc"`)
		if v, ok, err := parse(response); err != nil || !ok || v == nil || *v != "abc" {
			t.Errorf("%s string: %v, %v, %v", name, v, ok, err)
		}
	}
}

func TestJSONResponseHeaderNullableModel(t *testing.T) {
	response := &http.Response{StatusCode: 200, Header: http.Header{"X-One": {"null"}, "X-Strict": {"null"}}}
	if v, ok, err := ParseReadXOneHeader(response); err != nil || !ok || v != nil {
		t.Fatalf("nullable model: %v, %v, %v", v, ok, err)
	}
	if _, ok, err := ParseReadXStrictHeader(response); err == nil || !ok {
		t.Fatal("the same model outside oneOf must reject null")
	}
	response.Header.Set("X-One", `{"path":"/x"}`)
	if v, ok, err := ParseReadXOneHeader(response); err != nil || !ok || v == nil || v.GetPath() != "/x" {
		t.Fatalf("model: %v, %v, %v", v, ok, err)
	}
}

func TestJSONResponseHeaderMixed(t *testing.T) {
	for name, parse := range map[string]func(*http.Response) (*interface{}, bool, error){
		"X-Mixed":    ParseReadXMixedHeader,
		"X-Multiple": ParseReadXMultipleHeader,
	} {
		response := &http.Response{StatusCode: 200, Header: http.Header{name: {"null"}}}
		if v, ok, err := parse(response); err != nil || !ok || v != nil {
			t.Fatalf("%s null: %v, %v, %v", name, v, ok, err)
		}
		response.Header.Set(name, `"abc"`)
		if v, ok, err := parse(response); err != nil || !ok || v == nil || *v != "abc" {
			t.Fatalf("%s string: %v, %v, %v", name, v, ok, err)
		}
	}
}

func TestJSONResponseHeaderNullOnly(t *testing.T) {
	response := &http.Response{StatusCode: 200, Header: http.Header{}}
	if _, ok, err := ParseReadXOnlyHeader(response); err == nil || ok {
		t.Fatal("a required nullable header must be present")
	}
	for name, parse := range map[string]func(*http.Response) (*interface{}, bool, error){
		"X-Only":        ParseReadXOnlyHeader,
		"X-Null-Choice": ParseReadXNullChoiceHeader,
	} {
		response.Header.Set(name, "null")
		if v, ok, err := parse(response); err != nil || !ok || v != nil {
			t.Fatalf("%s null: %v, %v, %v", name, v, ok, err)
		}
		response.Header.Set(name, `"abc"`)
		if _, ok, err := parse(response); err == nil || !ok {
			t.Fatalf("%s must reject a string", name)
		}
	}
}
