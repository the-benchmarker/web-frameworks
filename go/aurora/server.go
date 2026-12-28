package main

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"math"
	"mime"
	"mime/multipart"
	"net/http"
	"net/url"
	"strings"

	"gitee.com/aurora-engine/aurora"
)

type Server struct{ *aurora.Engine }

func (server *Server) Server() {}

func (server *Server) Router() {
	server.Get("/", empty)
	server.Post("/user", empty)
	server.Get("/user/{id}", user)
	server.Get("/serialization", serialization)
	server.Post("/deserialization", deserialization)
	server.Post("/upload", upload)
}

func bad(w http.ResponseWriter) { w.WriteHeader(http.StatusBadRequest) }
func jsonResponse(w http.ResponseWriter, value interface{}) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}
func ascii(value string, low, high byte) bool {
	if len(value) != 8 {
		return false
	}
	for i := range value {
		if value[i] < low || value[i] > high {
			return false
		}
	}
	return true
}

func user(w http.ResponseWriter, _ *http.Request, id string) {
	id, err := url.PathUnescape(id)
	if err != nil || !ascii(id, '0', '9') {
		bad(w)
		return
	}
	jsonResponse(w, map[string]string{"id": id})
}
func serialization(w http.ResponseWriter, r *http.Request) {
	query, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		bad(w)
		return
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	jsonResponse(w, items)
}
func deserialization(w http.ResponseWriter, r *http.Request, payload interface{}) {
	if !jsonType(r.Header.Get("Content-Type")) {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		bad(w)
		return
	}
	object, ok := payload.(map[string]interface{})
	if !ok {
		bad(w)
		return
	}
	items, ok := object["items"].([]interface{})
	if !ok || len(items) != 100 {
		bad(w)
		return
	}
	var checksum int64
	for _, item := range items {
		fields, ok := item.(map[string]interface{})
		if !ok {
			bad(w)
			return
		}
		id, ok := fields["id"].(float64)
		if !ok || math.Trunc(id) != id || id < 0 || id > 1_000_000 {
			bad(w)
			return
		}
		checksum += int64(id)
	}
	jsonResponse(w, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(w http.ResponseWriter, r *http.Request) {
	if media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type")); err != nil || media != "multipart/form-data" || !validBoundary(params["boundary"]) {
		if err != nil || media != "multipart/form-data" {
			w.WriteHeader(http.StatusUnsupportedMediaType)
		} else {
			bad(w)
		}
		return
	}
	form := r.MultipartForm
	if form == nil {
		bad(w)
		return
	}
	defer form.RemoveAll()
	if values := form.Value["file"]; len(values) > 0 {
		for _, value := range values {
			if value != "" {
				bad(w)
				return
			}
		}
	}
	var fileHeader *multipart.FileHeader
	for _, candidate := range form.File["file"] {
		if candidate.Filename == "" {
			continue
		}
		if fileHeader != nil {
			bad(w)
			return
		}
		fileHeader = candidate
	}
	if fileHeader == nil {
		bad(w)
		return
	}
	file, err := fileHeader.Open()
	if err != nil {
		bad(w)
		return
	}
	defer file.Close()
	hash := sha256.New()
	buffer := make([]byte, 32*1024)
	var first, last *int
	for {
		n, readErr := file.Read(buffer)
		if n > 0 {
			if first == nil {
				value := int(buffer[0])
				first = &value
			}
			value := int(buffer[n-1])
			last = &value
			_, _ = hash.Write(buffer[:n])
		}
		if readErr == io.EOF {
			break
		}
		if readErr != nil {
			bad(w)
			return
		}
	}
	jsonResponse(w, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, hex.EncodeToString(hash.Sum(nil))})
}
func jsonType(value string) bool {
	media, _, err := mime.ParseMediaType(value)
	return err == nil && (media == "application/json" || media == "text/x-json" || media == "application/jsonrequest" || strings.HasSuffix(media, "+json"))
}
func validBoundary(value string) bool {
	if len(value) == 0 || len(value) > 70 || value[len(value)-1] == ' ' {
		return false
	}
	for i := range value {
		if !strings.ContainsRune("0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'()+_,-./:=? ", rune(value[i])) {
			return false
		}
	}
	return true
}
