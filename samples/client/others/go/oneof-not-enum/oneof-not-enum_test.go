package openapi

import (
	"encoding/json"
	"testing"
)

func TestStringEnumScope(t *testing.T) {
	cases := []struct {
		name    string
		model   interface{}
		payload string
		valid   bool
	}{
		{"Known accepts known", &Known{}, `{"kind":"known"}`, true},
		{"Known rejects other", &Known{}, `{"kind":"other"}`, false},
		{"Other rejects known", &Other{}, `{"kind":"known"}`, false},
		{"Other accepts other", &Other{}, `{"kind":"other"}`, true},
		{"Known accepts KIND", &Known{}, `{"KIND":"known"}`, true},
		{"Other rejects KIND", &Other{}, `{"KIND":"known"}`, false},
		{"ordinary enum accepts unknown", &OrdinaryEnum{}, `{"status":"future"}`, true},
		{"oneOf enum accepts public", &ComposedNullableEnum{}, `{"kind":"public"}`, true},
		{"oneOf enum rejects bogus", &ComposedNullableEnum{}, `{"kind":"bogus"}`, false},
		{"anyOf enum accepts restricted", &ComposedNullableEnum{}, `{"otherKind":"restricted"}`, true},
		{"anyOf enum rejects bogus", &ComposedNullableEnum{}, `{"otherKind":"bogus"}`, false},
		{"type union enum accepts public", &ComposedNullableEnum{}, `{"strictKind":"public"}`, true},
		{"type union enum rejects null excluded by enum", &ComposedNullableEnum{}, `{"strictKind":null}`, false},
		{"oneOf string parent rejects null", &ComposedNullableEnum{}, `{"oneOfStringParent":null}`, false},
		{"oneOf string parent accepts public", &ComposedNullableEnum{}, `{"oneOfStringParent":"public"}`, true},
		{"oneOf string parent rejects bogus", &ComposedNullableEnum{}, `{"oneOfStringParent":"bogus"}`, false},
		{"anyOf string parent rejects null", &ComposedNullableEnum{}, `{"anyOfStringParent":null}`, false},
		{"anyOf string parent accepts restricted", &ComposedNullableEnum{}, `{"anyOfStringParent":"restricted"}`, true},
		{"anyOf string parent rejects bogus", &ComposedNullableEnum{}, `{"anyOfStringParent":"bogus"}`, false},
		{"oneOf nullable type parent accepts null", &ComposedNullableEnum{}, `{"nullableTypeParent":null}`, true},
	}
	for _, test := range cases {
		t.Run(test.name, func(t *testing.T) {
			err := json.Unmarshal([]byte(test.payload), test.model)
			if (err == nil) != test.valid {
				t.Errorf("UnmarshalJSON error = %v, valid = %v", err, test.valid)
			}
		})
	}
	var nullable ComposedNullableEnum
	if err := json.Unmarshal([]byte(`{"kind":null,"otherKind":null}`), &nullable); err != nil {
		t.Fatalf("explicit null branches rejected: %v", err)
	}
	if !nullable.Kind.IsSet() || nullable.Kind.Get() != nil ||
		!nullable.OtherKind.IsSet() || nullable.OtherKind.Get() != nil || nullable.StrictKind.IsSet() {
		t.Errorf("explicit null must be set and omitted enum must be unset: %+v", nullable)
	}

	var known TaggedUnion
	if err := json.Unmarshal([]byte(`{"kind":"known"}`), &known); err != nil || known.Known == nil || known.Other != nil {
		t.Errorf("known union variant: %+v, error: %v", known, err)
	}
	var other TaggedUnion
	if err := json.Unmarshal([]byte(`{"kind":"other"}`), &other); err != nil || other.Other == nil || other.Known != nil {
		t.Errorf("other union variant: %+v, error: %v", other, err)
	}
}
