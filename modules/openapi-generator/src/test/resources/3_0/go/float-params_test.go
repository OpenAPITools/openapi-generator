package floatparams

import (
	"net/url"
	"testing"
)

func TestFloatParameterPrecision(t *testing.T) {
	query := url.Values{}
	parameterAddToHeaderOrQuery(query, "lat", 52.520008123, "form", "")
	if got := query.Get("lat"); got != "52.520008123" {
		t.Errorf("float64 lat: got %q, want %q", got, "52.520008123")
	}

	headers := map[string]string{}
	parameterAddToHeaderOrQuery(headers, "X-Radius", float32(0.1), "simple", "")
	if got := headers["X-Radius"]; got != "0.1" {
		t.Errorf("float32 X-Radius: got %q, want %q", got, "0.1")
	}
}
