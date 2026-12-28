package main

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"log"
	"math/big"
	"mime"
	"mime/multipart"
	"net/http"
	"net/url"
	"strings"
)

func respond(w http.ResponseWriter, v any) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(v)
}
func bad(w http.ResponseWriter) { w.WriteHeader(http.StatusBadRequest) }
func media(r *http.Request) string {
	s, _, _ := strings.Cut(r.Header.Get("Content-Type"), ";")
	return strings.ToLower(strings.TrimSpace(s))
}

func jsonMediaType(contentType string) bool {
	mediaType, _, err := mime.ParseMediaType(contentType)
	if err != nil {
		return false
	}
	switch mediaType {
	case "application/json", "text/x-json", "application/jsonrequest":
		return true
	}
	_, subtype, ok := strings.Cut(mediaType, "/")
	return ok && len(subtype) > len("+json") && strings.HasSuffix(subtype, "+json")
}
func main() {
	mux := http.NewServeMux()
	mux.HandleFunc("GET /{$}", func(w http.ResponseWriter, _ *http.Request) {})
	mux.HandleFunc("POST /user", func(w http.ResponseWriter, _ *http.Request) {})
	mux.HandleFunc("GET /user/{id}", user)
	mux.HandleFunc("GET /api/v2/organizations/current/projects/active/releases/latest/builds/summary", func(w http.ResponseWriter, _ *http.Request) {})
	mux.HandleFunc("GET /api/v2/organizations/{org}/projects/active/releases/{release}/builds/summary", buildSummary)
	mux.HandleFunc("GET /serialization", serialization)
	mux.HandleFunc("POST /deserialization", deserialization)
	mux.HandleFunc("POST /upload", upload)

	server := &http.Server{
		Addr:     ":3000",
		Handler:  mux,
		ErrorLog: log.New(io.Discard, "", 0),
	}
	_ = server.ListenAndServe()
}

func user(w http.ResponseWriter, r *http.Request) {
	id := r.PathValue("id")
	if !asciiRange(id, '0', '9') {
		badRequest(w)
		return
	}
	writeJSON(w, map[string]string{"id": id})
}

func buildSummary(w http.ResponseWriter, r *http.Request) {
	org, release := r.PathValue("org"), r.PathValue("release")
	if !asciiRange(org, '0', '9') || !asciiRange(release, '0', '9') {
		badRequest(w)
		return
	}
	writeJSON(w, map[string]string{"org": org, "release": release})
}

func serialization(w http.ResponseWriter, r *http.Request) {
	query, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !asciiRange(query["seed"][0], 'a', 'z') {
		badRequest(w)
		return
	}

	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	writeJSON(w, items)
}

func deserialization(w http.ResponseWriter, r *http.Request) {
	mediaType, _, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || !isJSON(mediaType) {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		badRequest(w)
		return
	}

	decoder := json.NewDecoder(r.Body)
	var body map[string]json.RawMessage
	var trailing json.RawMessage
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF {
		badRequest(w)
		return
	}

	var items []map[string]json.RawMessage
	if json.Unmarshal(body["items"], &items) != nil || len(items) != 100 {
		badRequest(w)
		return
	}

	var checksum int64
	for _, item := range items {
		raw := item["id"]
		if len(raw) == 0 || !((raw[0] >= '0' && raw[0] <= '9') || raw[0] == '-') {
			badRequest(w)
			return
		}
		id, ok := new(big.Rat).SetString(string(raw))
		if !ok || !id.IsInt() || id.Sign() < 0 || !id.Num().IsInt64() || id.Num().Int64() > 1_000_000 {
			badRequest(w)
			return
		}
		checksum += id.Num().Int64()
	}
	writeJSON(w, map[string]int64{"count": 100, "checksum": checksum})
}

func upload(w http.ResponseWriter, r *http.Request) {
	contentType := r.Header.Get("Content-Type")
	mediaType := strings.TrimSpace(strings.SplitN(contentType, ";", 2)[0])
	if !strings.EqualFold(mediaType, "multipart/form-data") {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	_, params, err := mime.ParseMediaType(contentType)
	if err != nil || !validBoundary(params["boundary"]) {
		badRequest(w)
		return
	}
	// An EOF while parsing part headers is otherwise indistinguishable from a
	// completed multipart body. Preserve EOF only for a final boundary line.
	body := &multipartBody{source: r.Body, finalBoundary: "--" + params["boundary"] + "--", matches: true}
	reader := multipart.NewReader(body, params["boundary"])

	var first, last *byte
	var digest string
	fileFields := 0
	validFile := false
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			badRequest(w)
			return
		}

		_, disposition, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil {
			badRequest(w)
			return
		}
		filename, hasFilename := disposition["filename"]
		if disposition["name"] == "file" && !(hasFilename && filename == "") {
			fileFields++
			if hasFilename {
				hash := sha256.New()
				buffer := make([]byte, 32*1024)
				for {
					n, readErr := part.Read(buffer)
					if n > 0 {
						if first == nil {
							value := buffer[0]
							first = &value
						}
						value := buffer[n-1]
						last = &value
						_, _ = hash.Write(buffer[:n])
					}
					if readErr == io.EOF {
						break
					}
					if readErr != nil {
						badRequest(w)
						return
					}
				}
				digest = hex.EncodeToString(hash.Sum(nil))
				validFile = true
			}
		}
		if _, err := io.Copy(io.Discard, part); err != nil {
			badRequest(w)
			return
		}
		_ = part.Close()
	}
	if fileFields != 1 || !validFile {
		badRequest(w)
		return
	}
	writeJSON(w, map[string]any{"first_byte": first, "last_byte": last, "checksum": digest})
}

func asciiRange(value string, low, high byte) bool {
	if len(value) != 8 {
		return false
	}
	for i := range len(value) {
		if value[i] < low || value[i] > high {
			return false
		}
	}
	return true
}

func isJSON(mediaType string) bool {
	return mediaType == "application/json" || mediaType == "application/jsonrequest" ||
		mediaType == "text/x-json" || strings.HasSuffix(mediaType, "+json")
}

func validBoundary(boundary string) bool {
	if len(boundary) == 0 || len(boundary) > 70 || boundary[len(boundary)-1] == ' ' {
		return false
	}
	for i := range len(boundary) {
		c := boundary[i]
		if !((c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') ||
			(c >= 'a' && c <= 'z') || strings.ContainsRune("'()+_,.-/:=? ", rune(c))) {
			return false
		}
	}
	return true
}

type multipartBody struct {
	source        io.Reader
	finalBoundary string
	position      int
	matches       bool
}

func (body *multipartBody) Read(buffer []byte) (int, error) {
	n, err := body.source.Read(buffer)
	for _, char := range buffer[:n] {
		switch {
		case char == '\n':
			body.position = 0
			body.matches = true
		case !body.matches:
		case body.position < len(body.finalBoundary):
			if char == body.finalBoundary[body.position] {
				body.position++
			} else {
				body.matches = false
			}
		case char != ' ' && char != '\t' && char != '\r':
			body.matches = false
		}
	}
	if err == io.EOF && (!body.matches || body.position != len(body.finalBoundary)) {
		err = io.ErrUnexpectedEOF
	}
	return n, err
}

func writeJSON(w http.ResponseWriter, value any) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}

func badRequest(w http.ResponseWriter) {
	w.WriteHeader(http.StatusBadRequest)
}
