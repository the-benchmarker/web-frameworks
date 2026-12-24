package controllers

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"math/big"
	"mime"
	"net/http"
	"net/url"
	"strings"
)

func respond(w http.ResponseWriter, value any) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}

func bad(w http.ResponseWriter) { w.WriteHeader(http.StatusBadRequest) }

func mediaType(r *http.Request) string {
	value, _, _ := strings.Cut(r.Header.Get("Content-Type"), ";")
	return strings.ToLower(strings.TrimSpace(value))
}

func isJSON(media string) bool {
	return media == "application/json" || media == "text/x-json" ||
		media == "application/jsonrequest" ||
		(strings.Contains(media, "/") && strings.HasSuffix(media, "+json"))
}

func validASCII(value string, low, high byte) bool {
	if len(value) != 8 { return false }
	for i := 0; i < len(value); i++ {
		if value[i] < low || value[i] > high { return false }
	}
	return true
}

func registerRoutes(register func(string, string, http.HandlerFunc)) {
	empty := func(http.ResponseWriter, *http.Request) {}
	register("GET", "/", empty)
	register("POST", "/user", empty)
	register("GET", "/user/{id}", func(w http.ResponseWriter, r *http.Request) {
		id := r.PathValue("id")
		if !validASCII(id, '0', '9') { bad(w); return }
		respond(w, map[string]string{"id": id})
	})
	register("GET", "/serialization", func(w http.ResponseWriter, r *http.Request) {
		query, err := url.ParseQuery(r.URL.RawQuery)
		if err != nil || len(query) != 1 || len(query["seed"]) != 1 ||
			!validASCII(query.Get("seed"), 'a', 'z') { bad(w); return }
		items := make([]map[string]string, 100)
		for i := range items { items[i] = map[string]string{"seed": query.Get("seed")} }
		respond(w, items)
	})
	register("POST", "/deserialization", func(w http.ResponseWriter, r *http.Request) {
		if !isJSON(mediaType(r)) { w.WriteHeader(http.StatusUnsupportedMediaType); return }
		if r.URL.RawQuery != "" { bad(w); return }
		var body struct { Items []struct { ID json.RawMessage `json:"id"` } `json:"items"` }
		decoder := json.NewDecoder(r.Body)
		if decoder.Decode(&body) != nil || len(body.Items) != 100 { bad(w); return }
		var extra any
		if decoder.Decode(&extra) != io.EOF { bad(w); return }
		var checksum int64
		for _, item := range body.Items {
			raw := string(item.ID)
			if len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || len(raw) > 128 {
				bad(w); return
			}
			value, ok := new(big.Rat).SetString(raw)
			if !ok || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
				bad(w); return
			}
			checksum += value.Num().Int64()
		}
		respond(w, map[string]int64{"count": 100, "checksum": checksum})
	})
	register("POST", "/upload", func(w http.ResponseWriter, r *http.Request) {
		if mediaType(r) != "multipart/form-data" { w.WriteHeader(http.StatusUnsupportedMediaType); return }
		_, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
		boundary := params["boundary"]
		if err != nil || len(boundary) == 0 || len(boundary) > 70 || strings.HasSuffix(boundary, " ") {
			bad(w); return
		}
		for _, c := range boundary {
			if !strings.ContainsRune("0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'()+_,-./:=? ", c) {
				bad(w); return
			}
		}
		reader, err := r.MultipartReader()
		if err != nil { bad(w); return }
		var first, last *int
		var checksum string
		count := 0
		for {
			part, err := reader.NextRawPart()
			if err == io.EOF { break }
			if err != nil { bad(w); return }
			_, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
			if err != nil { part.Close(); bad(w); return }
			if fields["name"] == "file" && fields["filename"] != "" {
				count++
				hash := sha256.New()
				buf := make([]byte, 32768)
				for {
					n, err := part.Read(buf)
					if n > 0 {
						if first == nil { v := int(buf[0]); first = &v }
						v := int(buf[n-1]); last = &v
						_, _ = hash.Write(buf[:n])
					}
					if err == io.EOF { break }
					if err != nil { part.Close(); bad(w); return }
				}
				checksum = hex.EncodeToString(hash.Sum(nil))
			} else if fields["name"] == "file" {
				if _, hasFilename := fields["filename"]; !hasFilename { count++ }
			}
			if _, err := io.Copy(io.Discard, part); err != nil { part.Close(); bad(w); return }
			part.Close()
		}
		if count != 1 || checksum == "" { bad(w); return }
		respond(w, struct {
			First *int `json:"first_byte"`
			Last *int `json:"last_byte"`
			Checksum string `json:"checksum"`
		}{first, last, checksum})
	})
}

func dispatch(w *writer, req *http.Request, id string) {
    if id != "" { req.SetPathValue("id", id) }
    registerRoutes(func(method, path string, h http.HandlerFunc) {
        if req.Method == method && (req.URL.Path == path || (path == "/user/{id}" && strings.HasPrefix(req.URL.Path, "/user/"))) { h(w, req) }
    })
}
type writer struct { headers http.Header; status int; body bytes.Buffer }
func (w *writer) Header() http.Header { return w.headers }
func (w *writer) WriteHeader(status int) { if w.status == 0 { w.status = status } }
func (w *writer) Write(b []byte) (int,error) { if w.status == 0 { w.status = 200 }; return w.body.Write(b) }
