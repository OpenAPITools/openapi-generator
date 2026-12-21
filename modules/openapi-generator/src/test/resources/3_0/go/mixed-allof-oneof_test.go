package openapi

import (
	"encoding/json"
	"testing"

	"github.com/stretchr/testify/require"
)

func TestMixedAllOfOneOf(t *testing.T) {
	for _, tc := range []struct {
		input string
		model interface{}
	}{
		{`{"id":"1","name":"Kit","note":null,"meow":"hi"}`, &NamedPet{}},
		{`{"id":"2","name":"Rex","bark":"woof","state":"paid"}`, &NamedPet{}},
		{`{"id":"3","label":"cat","meow":"hi"}`, &InlineBase{}},
		{`{"id":"4","chirp":"tweet"}`, &InlineAlternative{}},
		{`{"id":"5","name":"Kit","meow":"hi"}`, &ClosedPet{}},
		{`null`, &MaybePet{}},
		{`{"owner":"Alice"}`, &NamedPetCommon{}},
		{`{"code":"K"}`, &PetCat{}},
		{`{"meow":"hi"}`, &Cat{}},
	} {
		require.NoError(t, json.Unmarshal([]byte(tc.input), tc.model))
		wire, err := json.Marshal(tc.model)
		require.NoError(t, err)
		require.JSONEq(t, tc.input, string(wire))
	}
	for _, input := range []string{
		`{"id":"1","meow":"hi"}`,
		`{"name":"Kit","meow":"hi"}`,
		`{"id":"1","name":"Kit"}`,
		`{"id":"1","name":"Kit","meow":"hi","bark":"woof"}`,
	} {
		require.Error(t, json.Unmarshal([]byte(input), &NamedPet{}))
	}
	_, err := json.Marshal(Pet{Id: "1", Cat: &Cat{Meow: "hi"}, Dog: &Dog{Bark: "woof"}})
	require.Error(t, err)
}
