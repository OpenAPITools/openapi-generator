package main

import (
	"context"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"testing"

	"github.com/stretchr/testify/require"
	sw "go-petstore"
)

func TestUploadFileReturnsReadError(t *testing.T) {
	requests := 0
	server := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		requests++
		w.Header().Set("Content-Type", "application/json")
		w.Write([]byte(`{}`))
	}))
	defer server.Close()

	cfg := sw.NewConfiguration()
	cfg.Servers = sw.ServerConfigurations{{URL: server.URL}}
	api := sw.NewAPIClient(cfg).PetAPI

	path := filepath.Join(t.TempDir(), "pet.txt")
	require.NoError(t, os.WriteFile(path, []byte("pet"), 0600))
	file, err := os.Open(path)
	require.NoError(t, err)
	// a closed file cannot be read
	require.NoError(t, file.Close())

	_, _, err = api.UploadFile(context.Background(), 1).File(file).Execute()
	require.ErrorIs(t, err, os.ErrClosed)
	require.Zero(t, requests, "the request must not be sent without the file")
}
