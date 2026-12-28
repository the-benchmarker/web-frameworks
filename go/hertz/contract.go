package main

import (
	"bytes"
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

	"github.com/cloudwego/hertz/pkg/app"
)

func bad(ctx *app.RequestContext)                             { ctx.SetStatusCode(http.StatusBadRequest) }
func jsonResponse(ctx *app.RequestContext, value interface{}) { ctx.JSON(http.StatusOK, value) }
func user(ctx *app.RequestContext) {
	id, err := url.PathUnescape(ctx.Param("id"))
	if err != nil || !ascii(id, '0', '9') {
		bad(ctx)
		return
	}
	jsonResponse(ctx, map[string]string{"id": id})
}
func serialization(ctx *app.RequestContext) {
	query, err := url.ParseQuery(string(ctx.URI().QueryString()))
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		bad(ctx)
		return
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	jsonResponse(ctx, items)
}
func deserialization(ctx *app.RequestContext) {
	media, _, err := mime.ParseMediaType(string(ctx.Request.Header.ContentType()))
	if err != nil || !jsonType(media) {
		ctx.SetStatusCode(http.StatusUnsupportedMediaType)
		return
	}
	if len(ctx.URI().QueryString()) != 0 {
		bad(ctx)
		return
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(bytes.NewReader(ctx.Request.Body()))
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		bad(ctx)
		return
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(ctx)
			return
		}
		checksum += value.Num().Int64()
	}
	jsonResponse(ctx, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(ctx *app.RequestContext) {
	contentType := string(ctx.Request.Header.ContentType())
	media, params, err := mime.ParseMediaType(contentType)
	if err != nil || media != "multipart/form-data" {
		ctx.SetStatusCode(http.StatusUnsupportedMediaType)
		return
	}
	if !validBoundary(params["boundary"]) {
		bad(ctx)
		return
	}
	form, err := ctx.MultipartForm()
	if err != nil {
		bad(ctx)
		return
	}
	defer ctx.Request.RemoveMultipartFormFiles()
	if values := form.Value["file"]; len(values) > 0 {
		for _, value := range values {
			if value != "" {
				bad(ctx)
				return
			}
		}
	}
	files := form.File["file"]
	var fileHeader *multipart.FileHeader
	for _, candidate := range files {
		if candidate.Filename == "" {
			continue
		}
		if fileHeader != nil {
			bad(ctx)
			return
		}
		fileHeader = candidate
	}
	if fileHeader == nil {
		bad(ctx)
		return
	}
	file, err := fileHeader.Open()
	if err != nil {
		bad(ctx)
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
			bad(ctx)
			return
		}
	}
	jsonResponse(ctx, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, hex.EncodeToString(hash.Sum(nil))})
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
	return value == "application/json" || value == "text/x-json" || value == "application/jsonrequest" || strings.HasSuffix(value, "+json")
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
