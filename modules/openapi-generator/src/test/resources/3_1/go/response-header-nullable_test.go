package openapi

import (
	"net/http"
	"testing"
)

func TestJSONResponseHeaderNullableStrings(t *testing.T) {
	strict := &http.Response{StatusCode: 200, Header: http.Header{"X-Text": {"null"}}}
	if _, ok, err := ParseReadXTextHeader(strict); err == nil || !ok {
		t.Fatal("a plain string must not inherit nullability from a union")
	}
	strict.Header.Set("X-Blocked", "null")
	if _, ok, err := ParseReadXBlockedHeader(strict); err == nil || !ok {
		t.Fatal("a null branch must not override type: string")
	}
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
	response := &http.Response{StatusCode: 200, Header: http.Header{"X-Mixed": {"null"}, "X-Multiple": {"null"}}}
	if v, ok, err := ParseReadXMixedHeader(response); err != nil || !ok || v != nil {
		t.Fatalf("anyOf null: %v, %v, %v", v, ok, err)
	}
	if v, ok, err := ParseReadXMultipleHeader(response); err != nil || !ok || v != nil {
		t.Fatalf("type array null: %v, %v, %v", v, ok, err)
	}
	response.Header.Set("X-Mixed", `"abc"`)
	if v, ok, err := ParseReadXMixedHeader(response); err != nil || !ok || v == nil || v.String == nil || *v.String != "abc" {
		t.Fatalf("anyOf string: %v, %v, %v", v, ok, err)
	}
	response.Header.Set("X-Multiple", `"abc"`)
	if v, ok, err := ParseReadXMultipleHeader(response); err != nil || !ok || v == nil || v.String == nil || *v.String != "abc" {
		t.Fatalf("type array string: %v, %v, %v", v, ok, err)
	}
	response.Header.Set("X-Multiple", "42")
	if v, ok, err := ParseReadXMultipleHeader(response); err != nil || !ok || v == nil || v.Int32 == nil || *v.Int32 != 42 {
		t.Fatalf("type array integer: %v, %v, %v", v, ok, err)
	}
	response.Header.Set("X-Mixed", "true")
	response.Header.Set("X-Multiple", "true")
	if _, ok, err := ParseReadXMixedHeader(response); !ok || err == nil {
		t.Fatal("anyOf must reject a boolean")
	}
	if _, ok, err := ParseReadXMultipleHeader(response); !ok || err == nil {
		t.Fatal("type array must reject a boolean")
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
