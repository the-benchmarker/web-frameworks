package main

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

	"github.com/goroute/route"
)

func bad(c route.Context) error { return c.String(http.StatusBadRequest, "") }
func serveUser(c route.Context, id string) error {
	if !ascii(id, '0', '9') {
		return bad(c)
	}
	return c.JSON(http.StatusOK, map[string]string{"id": id})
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
func serialization(c route.Context) error {
	query, err := url.ParseQuery(c.Request().URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !ascii(query["seed"][0], 'a', 'z') {
		return bad(c)
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	return c.JSON(http.StatusOK, items)
}
func deserialization(c route.Context) error {
	r := c.Request()
	if !jsonType(r.Header.Get("Content-Type")) {
		c.Response().WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	if r.URL.RawQuery != "" {
		return bad(c)
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	decoder := json.NewDecoder(r.Body)
	var trailing interface{}
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF || len(body.Items) != 100 {
		return bad(c)
	}
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		value, ok := new(big.Rat).SetString(raw)
		if !ok || len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			return bad(c)
		}
		checksum += value.Num().Int64()
	}
	return c.JSON(http.StatusOK, map[string]int64{"count": 100, "checksum": checksum})
}
func upload(c route.Context) error {
	r := c.Request()
	media, params, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || media != "multipart/form-data" {
		c.Response().WriteHeader(http.StatusUnsupportedMediaType)
		return nil
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) {
		return bad(c)
	}
	form, err := c.MultipartForm()
	if err != nil {
		return bad(c)
	}
	files := form.File["file"]
	if len(files) != 1 || files[0].Filename == "" {
		return bad(c)
	}
	file, err := files[0].Open()
	if err != nil {
		return bad(c)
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
			return bad(c)
		}
	}
	return c.JSON(http.StatusOK, struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, hex.EncodeToString(hash.Sum(nil))})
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
