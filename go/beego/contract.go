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

	"github.com/beego/beego/v2/server/web/context"
)

func bad(ctx *context.Context)                             { ctx.Output.SetStatus(http.StatusBadRequest) }
func jsonResponse(ctx *context.Context, value interface{}) { _ = ctx.JSONResp(value) }
func user(ctx *context.Context) {
	id, err := url.PathUnescape(ctx.Input.Param(":id"))
	if err != nil || !ascii(id, '0', '9') {
		bad(ctx)
		return
	}
	jsonResponse(ctx, map[string]string{"id": id})
}
func serialization(ctx *context.Context) {
	query, err := url.ParseQuery(ctx.Request.URL.RawQuery)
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
func deserialization(ctx *context.Context) {
	r := ctx.Request
	if !jsonType(r.Header.Get("Content-Type")) {
		ctx.Output.SetStatus(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		bad(ctx)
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
func upload(ctx *context.Context) {
	r := ctx.Request
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		ctx.Output.SetStatus(http.StatusUnsupportedMediaType)
		return
	}
	if !validBoundary(params["boundary"]) {
		bad(ctx)
		return
	}
	if err = ctx.Input.ParseFormOrMultiForm(64 << 20); err != nil || r.MultipartForm == nil {
		bad(ctx)
		return
	}
	defer r.MultipartForm.RemoveAll()
	if values := r.MultipartForm.Value["file"]; len(values) > 0 {
		for _, value := range values {
			if value != "" {
				bad(ctx)
				return
			}
		}
	}
	var fileHeader *multipart.FileHeader
	for _, candidate := range r.MultipartForm.File["file"] {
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
