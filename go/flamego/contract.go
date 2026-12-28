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

	"github.com/flamego/flamego"
)

func bad(c flamego.Context) { c.ResponseWriter().WriteHeader(http.StatusBadRequest) }
func jsonResponse(c flamego.Context, value interface{}) {
	c.ResponseWriter().Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(c.ResponseWriter()).Encode(value)
}
func user(c flamego.Context) {
	id := c.Param("id")
	if c.Request().URL.RawPath != "" {
		var err error
		id, err = url.PathUnescape(id)
		if err != nil {
			bad(c)
			return
		}
	}
	if !ascii(id, '0', '9') {
		bad(c)
		return
	}
	jsonResponse(c, map[string]string{"id": id})
}
func serialization(c flamego.Context) {
	r := c.Request().Request
	query, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		bad(c)
		return
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	jsonResponse(c, items)
}
func deserialization(c flamego.Context) {
	r := c.Request().Request
	if !jsonType(r.Header.Get("Content-Type")) {
		c.ResponseWriter().WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		bad(c)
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
		bad(c)
		return
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(c)
			return
		}
		checksum += value.Num().Int64()
	}
	jsonResponse(c, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(c flamego.Context) {
	r := c.Request().Request
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		c.ResponseWriter().WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		bad(c)
		return
	}
	reader := multipart.NewReader(&multipartBody{source: r.Body, finalBoundary: "--" + boundary, matches: true}, boundary)
	var first, last *int
	hasFile := false
	checksum := ""
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			bad(c)
			return
		}
		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			part.Close()
			bad(c)
			return
		}
		filename, named := fields["filename"]
		if fields["name"] == "file" && !named {
			part.Close()
			bad(c)
			return
		}
		if fields["name"] == "file" && filename != "" {
			if hasFile {
				part.Close()
				bad(c)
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
					bad(c)
					return
				}
			}
			checksum = hex.EncodeToString(hash.Sum(nil))
		}
		if _, err = io.Copy(io.Discard, part); err != nil {
			part.Close()
			bad(c)
			return
		}
		part.Close()
	}
	if !hasFile {
		bad(c)
		return
	}
	jsonResponse(c, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, checksum})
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
