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

	"github.com/aofei/air"
)

func bad(res *air.Response) { res.Status = http.StatusBadRequest }

func jsonResponse(res *air.Response, value interface{}) {
	_ = res.WriteJSON(value)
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

func serveUser(req *air.Request, res *air.Response) error {
	id := req.Param("id").Value().String()
	if req.HTTPRequest().URL.RawPath != "" {
		var err error
		id, err = url.PathUnescape(id)
		if err != nil {
			bad(res)
			return nil
		}
	}
	if !ascii(id, '0', '9') {
		bad(res)
		return nil
	}
	jsonResponse(res, map[string]string{"id": id})
	return nil
}

func serialization(req *air.Request, res *air.Response) error {
	query, err := url.ParseQuery(req.HTTPRequest().URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		bad(res)
		return nil
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	jsonResponse(res, items)
	return nil
}

func deserialization(req *air.Request, res *air.Response) error {
	r := req.HTTPRequest()
	if !jsonType(r.Header.Get("Content-Type")) {
		res.Status = http.StatusUnsupportedMediaType
		return nil
	}
	if r.URL.RawQuery != "" {
		bad(res)
		return nil
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(r.Body)
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		bad(res)
		return nil
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(res)
			return nil
		}
		checksum += value.Num().Int64()
	}
	jsonResponse(res, map[string]int64{"count": 100, "checksum": checksum})
	return nil
}

func upload(req *air.Request, res *air.Response) error {
	r := req.HTTPRequest()
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		res.Status = http.StatusUnsupportedMediaType
		return nil
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		bad(res)
		return nil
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
			bad(res)
			return nil
		}
		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			part.Close()
			bad(res)
			return nil
		}
		filename, named := fields["filename"]
		if fields["name"] == "file" && !named {
			part.Close()
			bad(res)
			return nil
		}
		if fields["name"] == "file" && named && filename != "" {
			if hasFile {
				part.Close()
				bad(res)
				return nil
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
					bad(res)
					return nil
				}
			}
			checksum = hex.EncodeToString(hash.Sum(nil))
		}
		if _, err = io.Copy(io.Discard, part); err != nil {
			part.Close()
			bad(res)
			return nil
		}
		part.Close()
	}
	if !hasFile {
		bad(res)
		return nil
	}
	jsonResponse(res, struct {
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

