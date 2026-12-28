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

	"github.com/cnotch/apirouter"
)

func badRequest(w http.ResponseWriter) { w.WriteHeader(http.StatusBadRequest) }

func writeJSON(w http.ResponseWriter, value interface{}) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}

func digits(value string) bool {
	if len(value) != 8 {
		return false
	}
	for i := range value {
		if value[i] < '0' || value[i] > '9' {
			return false
		}
	}
	return true
}

func letters(value string) bool {
	if len(value) != 8 {
		return false
	}
	for i := range value {
		if value[i] < 'a' || value[i] > 'z' {
			return false
		}
	}
	return true
}

func pathParameter(r *http.Request, value string) (string, error) {
	if r.URL.RawPath == "" {
		return value, nil
	}
	return url.PathUnescape(value)
}

func serialization(w http.ResponseWriter, r *http.Request, _ apirouter.Params) {
	query, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !letters(query["seed"][0]) {
		badRequest(w)
		return
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	writeJSON(w, items)
}

func jsonMediaType(value string) bool {
	typeName, _, err := mime.ParseMediaType(value)
	if err != nil {
		return false
	}
	return typeName == "application/json" || typeName == "text/x-json" ||
		typeName == "application/jsonrequest" || strings.HasSuffix(typeName, "+json")
}

func deserialization(w http.ResponseWriter, r *http.Request, _ apirouter.Params) {
	if !jsonMediaType(r.Header.Get("Content-Type")) {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		badRequest(w)
		return
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(r.Body)
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		badRequest(w)
		return
	}
	var checksum int64
	for _, item := range body.Items {
		value, ok := new(big.Rat).SetString(string(item.ID))
		if !ok || len(item.ID) == 0 || (item.ID[0] != '-' && (item.ID[0] < '0' || item.ID[0] > '9')) ||
			!value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			badRequest(w)
			return
		}
		checksum += value.Num().Int64()
	}
	writeJSON(w, map[string]int64{"count": 100, "checksum": checksum})
}

func upload(w http.ResponseWriter, r *http.Request, _ apirouter.Params) {
	mediaType, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || mediaType != "multipart/form-data" {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		badRequest(w)
		return
	}
	body := &multipartBody{source: r.Body, finalBoundary: "--" + boundary, matches: true}
	reader := multipart.NewReader(body, boundary)
	var first, last *int
	hasFile := false
	var checksum string
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			badRequest(w)
			return
		}
		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			part.Close()
			badRequest(w)
			return
		}
		filename, named := fields["filename"]
		if fields["name"] == "file" && !named {
			part.Close()
			badRequest(w)
			return
		}
		if fields["name"] == "file" && named && filename != "" {
			if hasFile {
				part.Close()
				badRequest(w)
				return
			}
			hasFile = true
			hash := sha256.New()
			buffer := make([]byte, 32*1024)
			for {
				n, readErr := part.Read(buffer)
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
					part.Close()
					badRequest(w)
					return
				}
			}
			checksum = hex.EncodeToString(hash.Sum(nil))
		}
		if _, err = io.Copy(io.Discard, part); err != nil {
			part.Close()
			badRequest(w)
			return
		}
		part.Close()
	}
	if !hasFile {
		badRequest(w)
		return
	}
	writeJSON(w, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, checksum})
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
			body.position, body.matches = 0, true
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
