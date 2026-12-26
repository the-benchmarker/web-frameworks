package main

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"math/big"
	"mime"
	"net/http"
	"net/url"
	"strings"

	gogo "github.com/Snocko-main/gogo"
)

func bad(res *gogo.Response)                             { res.Send(http.StatusBadRequest, "", "") }
func jsonResponse(res *gogo.Response, value interface{}) { res.JSON(http.StatusOK, value) }
func user(res *gogo.Response, req *gogo.Request) {
	id, err := url.PathUnescape(req.Param("id"))
	if err != nil || !ascii(id, '0', '9') {
		bad(res)
		return
	}
	jsonResponse(res, map[string]string{"id": id})
}
func serialization(res *gogo.Response, req *gogo.Request) {
	query, err := url.ParseQuery(req.Query())
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		bad(res)
		return
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	jsonResponse(res, items)
}
func deserialization(res *gogo.Response, req *gogo.Request) {
	if !jsonType(req.Header("content-type")) {
		res.Send(http.StatusUnsupportedMediaType, "", "")
		return
	}
	if req.Query() != "" {
		bad(res)
		return
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(bytes.NewReader(req.Body()))
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		bad(res)
		return
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(res)
			return
		}
		checksum += value.Num().Int64()
	}
	jsonResponse(res, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(res *gogo.Response, req *gogo.Request) {
	media, _, err := mime.ParseMediaType(req.Header("content-type"))
	if err != nil || media != "multipart/form-data" {
		res.Send(http.StatusUnsupportedMediaType, "", "")
		return
	}
	var first, last *int
	hasFile := false
	checksum := ""
	err = gogo.ParseMultipart(req.Header("content-type"), req.Body(), func(part *gogo.MultipartPart) error {
		disposition, fields, parseErr := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if parseErr != nil || disposition != "form-data" || fields["name"] == "" {
			return errBadMultipart
		}
		if fields["name"] != "file" {
			return nil
		}
		filename, named := fields["filename"]
		if !named {
			return errBadMultipart
		}
		if filename == "" {
			return nil
		}
		if hasFile {
			return errBadMultipart
		}
		hasFile = true
		if len(part.Data) > 0 {
			a, b := int(part.Data[0]), int(part.Data[len(part.Data)-1])
			first, last = &a, &b
		}
		digest := sha256Bytes(part.Data)
		checksum = digest
		return nil
	})
	if err != nil || !hasFile {
		bad(res)
		return
	}
	jsonResponse(res, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, checksum})
}

var errBadMultipart = &multipartError{}

type multipartError struct{}

func (*multipartError) Error() string { return "invalid multipart part" }
func sha256Bytes(value []byte) string { sum := sha256.Sum256(value); return hex.EncodeToString(sum[:]) }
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
