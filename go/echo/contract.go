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

	"github.com/labstack/echo/v5"
)

func bad(w http.ResponseWriter) { w.WriteHeader(http.StatusBadRequest) }
func jsonResponse(w http.ResponseWriter, value interface{}) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}
func valid(value string, low, high byte) bool {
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
	t, _, err := mime.ParseMediaType(value)
	return err == nil && (t == "application/json" || t == "text/x-json" || t == "application/jsonrequest" || strings.HasSuffix(t, "+json"))
}

func user(c *echo.Context) error {
	id := c.Param("id")
	if c.Request().URL.RawPath != "" {
		var err error
		id, err = url.PathUnescape(id)
		if err != nil {
			bad(c.Response())
			return nil
		}
	}
	if !valid(id, '0', '9') {
		bad(c.Response())
		return nil
	}
	jsonResponse(c.Response(), map[string]string{"id": id})
	return nil
}

func serialization(c *echo.Context) error {
	r := c.Request()
	q, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(q) != 1 || len(q["seed"]) != 1 || !valid(q["seed"][0], 'a', 'z') {
		bad(c.Response())
		return nil
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": q["seed"][0]}
	}
	jsonResponse(c.Response(), items)
	return nil
}

func deserialization(c *echo.Context) error {
	r := c.Request()
	if !jsonType(r.Header.Get("Content-Type")) {
		c.Response().WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	if r.URL.RawQuery != "" {
		bad(c.Response())
		return nil
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	d := json.NewDecoder(r.Body)
	var extra interface{}
	if d.Decode(&body) != nil || d.Decode(&extra) != io.EOF || len(body.Items) != 100 {
		bad(c.Response())
		return nil
	}
	var checksum int64
	for _, item := range body.Items {
		v, ok := new(big.Rat).SetString(string(item.ID))
		if !ok || len(item.ID) == 0 || (item.ID[0] != '-' && (item.ID[0] < '0' || item.ID[0] > '9')) || !v.IsInt() || v.Sign() < 0 || v.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(c.Response())
			return nil
		}
		checksum += v.Num().Int64()
	}
	jsonResponse(c.Response(), map[string]int64{"count": 100, "checksum": checksum})
	return nil
}

func upload(c *echo.Context) error {
	r := c.Request()
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		c.Response().WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		bad(c.Response())
		return nil
	}
	body := &multipartBody{source: r.Body, finalBoundary: "--" + boundary, matches: true}
	reader := multipart.NewReader(body, boundary)
	var first, last *int
	hasFile := false
	checksum := ""
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			bad(c.Response())
			return nil
		}
		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			part.Close()
			bad(c.Response())
			return nil
		}
		filename, named := fields["filename"]
		if fields["name"] == "file" && !named {
			part.Close()
			bad(c.Response())
			return nil
		}
		if fields["name"] == "file" && named && filename != "" {
			if hasFile {
				part.Close()
				bad(c.Response())
				return nil
			}
			hasFile = true
			hash := sha256.New()
			buf := make([]byte, 32*1024)
			for {
				n, er := part.Read(buf)
				if n > 0 {
					if first == nil {
						v := int(buf[0])
						first = &v
					}
					v := int(buf[n-1])
					last = &v
					_, _ = hash.Write(buf[:n])
				}
				if er == io.EOF {
					break
				}
				if er != nil {
					part.Close()
					bad(c.Response())
					return nil
				}
			}
			checksum = hex.EncodeToString(hash.Sum(nil))
		}
		if _, err = io.Copy(io.Discard, part); err != nil {
			part.Close()
			bad(c.Response())
			return nil
		}
		part.Close()
	}
	if !hasFile {
		bad(c.Response())
		return nil
	}
	jsonResponse(c.Response(), struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, checksum})
	return nil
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
