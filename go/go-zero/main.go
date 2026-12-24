package main

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"math/big"
	"mime"
	"mime/multipart"
	"net/http"
	"net/url"
	"strings"

	"github.com/zeromicro/go-zero/core/logx"
	"github.com/zeromicro/go-zero/rest"
	"github.com/zeromicro/go-zero/rest/httpx"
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
	engine := rest.MustNewServer(rest.RestConf{Port: 3000, Timeout: 3000, MaxConns: 1000000})
	defer engine.Stop()
	logx.Disable()
	register := func(method, path string, handler http.HandlerFunc) {
		engine.AddRoutes([]rest.Route{{Method: method, Path: path, Handler: handler}})
	}
	register("GET", "/", func(w http.ResponseWriter, r *http.Request) {})
	register("POST", "/user", func(w http.ResponseWriter, r *http.Request) {})
	register("GET", "/user/:id", func(w http.ResponseWriter, r *http.Request) {
		var path struct {
			ID string `path:"id"`
		}
		if err := httpx.ParsePath(r, &path); err != nil {
			bad(w)
			return
		}
		id := path.ID
		if len(id) != 8 {
			bad(w)
			return
		}
		for _, c := range id {
			if c < '0' || c > '9' {
				bad(w)
				return
			}
		}
		respond(w, map[string]string{"id": id})
	})
	register("GET", "/serialization", func(w http.ResponseWriter, r *http.Request) {
		q, err := url.ParseQuery(r.URL.RawQuery)
		if err != nil || len(q) != 1 || len(q["seed"]) != 1 {
			bad(w)
			return
		}
		seed := q.Get("seed")
		if len(seed) != 8 {
			bad(w)
			return
		}
		for _, c := range seed {
			if c < 'a' || c > 'z' {
				bad(w)
				return
			}
		}
		result := make([]map[string]string, 100)
		for i := range result {
			result[i] = map[string]string{"seed": seed}
		}
		respond(w, result)
	})
	register("POST", "/deserialization", func(w http.ResponseWriter, r *http.Request) {
		if !jsonMediaType(r.Header.Get("Content-Type")) {
			w.WriteHeader(http.StatusUnsupportedMediaType)
			return
		}
		if r.URL.RawQuery != "" {
			bad(w)
			return
		}
		var body struct {
			Items []struct {
				ID json.RawMessage `json:"id"`
			} `json:"items"`
		}
		dec := json.NewDecoder(r.Body)
		if dec.Decode(&body) != nil || len(body.Items) != 100 {
			bad(w)
			return
		}
		var extra any
		if dec.Decode(&extra) != io.EOF {
			bad(w)
			return
		}
		sum := int64(0)
		for _, it := range body.Items {
			s := string(it.ID)
			if len(s) == 0 || (s[0] != '-' && (s[0] < '0' || s[0] > '9')) {
				bad(w)
				return
			}
			var n json.Number
			if json.Unmarshal(it.ID, &n) != nil {
				bad(w)
				return
			}
			v, ok := new(big.Rat).SetString(string(n))
			if !ok || !v.IsInt() || v.Sign() < 0 || v.Cmp(big.NewRat(1000000, 1)) > 0 {
				bad(w)
				return
			}
			sum += v.Num().Int64()
		}
		respond(w, map[string]int64{"count": 100, "checksum": sum})
	})
	register("POST", "/upload", func(w http.ResponseWriter, r *http.Request) {
		if media(r) != "multipart/form-data" {
			w.WriteHeader(http.StatusUnsupportedMediaType)
			return
		}
		_, p, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
		b := p["boundary"]
		if err != nil || len(b) == 0 || len(b) > 70 || strings.HasSuffix(b, " ") {
			bad(w)
			return
		}
		for _, c := range b {
			if !strings.ContainsRune("0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'()+_,-./:=? ", c) {
				bad(w)
				return
			}
		}
		// A sentinel prevents truncated part headers from looking like a clean
		// EOF. Valid requests stop at the real closing boundary before it.
		reader := multipart.NewReader(
			io.MultiReader(r.Body, strings.NewReader("\r\n\x00\r\n\r\n")),
			b,
		)
		count := 0
		var first, last *int
		var digest string
		for {
			part, e := reader.NextRawPart()
			if e == io.EOF {
				break
			}
			if e != nil {
				bad(w)
				return
			}
			disposition, params, e := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
			name, named := params["name"]
			filename, hasFilename := params["filename"]
			if e != nil || disposition != "form-data" || !named || name == "" ||
				(name == "file" && !hasFilename) {
				part.Close()
				bad(w)
				return
			}
			if name == "file" && filename != "" {
				count++
				hash := sha256.New()
				buf := make([]byte, 32768)
				for {
					n, er := part.Read(buf)
					if n > 0 {
						if first == nil {
							x := int(buf[0])
							first = &x
						}
						x := int(buf[n-1])
						last = &x
						_, _ = hash.Write(buf[:n])
					}
					if er == io.EOF {
						break
					}
					if er != nil {
						part.Close()
						bad(w)
						return
					}
				}
				digest = hex.EncodeToString(hash.Sum(nil))
			}
			if _, e = io.Copy(io.Discard, part); e != nil {
				part.Close()
				bad(w)
				return
			}
			part.Close()
		}
		if count != 1 {
			bad(w)
			return
		}
		respond(w, struct {
			First    *int   `json:"first_byte"`
			Last     *int   `json:"last_byte"`
			Checksum string `json:"checksum"`
		}{first, last, digest})
	})
	engine.Start()
}
