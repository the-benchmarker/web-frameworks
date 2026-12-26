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

	"github.com/poteto-go/poteto"
)

func bad(ctx poteto.Context) error { ctx.WriteHeader(http.StatusBadRequest); return nil }
func user(ctx poteto.Context) error {
	id, ok := ctx.PathParam("id")
	if !ok || !ascii(id, '0', '9') {
		return bad(ctx)
	}
	return ctx.JSON(http.StatusOK, map[string]string{"id": id})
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
func serialization(ctx poteto.Context) error {
	query, err := url.ParseQuery(ctx.GetRequest().URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		return bad(ctx)
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	return ctx.JSON(http.StatusOK, items)
}
func deserialization(ctx poteto.Context) error {
	r := ctx.GetRequest()
	if !jsonType(r.Header.Get("Content-Type")) {
		ctx.WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	if r.URL.RawQuery != "" {
		return bad(ctx)
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(r.Body)
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		return bad(ctx)
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			return bad(ctx)
		}
		checksum += value.Num().Int64()
	}
	return ctx.JSON(http.StatusOK, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(ctx poteto.Context) error {
	r := ctx.GetRequest()
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		ctx.WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		return bad(ctx)
	}
	reader := multipart.NewReader(r.Body, boundary)
	var first, last *int
	hasFile := false
	checksum := ""
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			return bad(ctx)
		}
		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			part.Close()
			return bad(ctx)
		}
		filename, named := fields["filename"]
		if fields["name"] == "file" && !named {
			part.Close()
			return bad(ctx)
		}
		if fields["name"] == "file" && filename != "" {
			if hasFile {
				part.Close()
				return bad(ctx)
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
					return bad(ctx)
				}
			}
			checksum = hex.EncodeToString(hash.Sum(nil))
		}
		if _, err = io.Copy(io.Discard, part); err != nil {
			part.Close()
			return bad(ctx)
		}
		part.Close()
	}
	if !hasFile {
		return bad(ctx)
	}
	return ctx.JSON(http.StatusOK, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, checksum})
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
