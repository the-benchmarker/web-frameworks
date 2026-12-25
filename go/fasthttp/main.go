package main

import (
	"encoding/json/jsontext"
	"encoding/json/v2"
	"io"
	"log"
	"math/big"
	"mime"
	"os"
	"strconv"
	"strings"

	"github.com/valyala/fasthttp"
)

func main() {
	server := fasthttp.Server{
		Handler: handler,
		Logger:  log.New(io.Discard, "", 0),
		// Validate the media type before reading multipart parts in upload.
		DisablePreParseMultipartForm: true,
	}
	if err := server.ListenAndServe(":3000"); err != nil {
		os.Exit(1)
	}
}

func handler(ctx *fasthttp.RequestCtx) {
	path := string(ctx.Path())
	switch {
	case ctx.IsGet() && path == "/", ctx.IsPost() && path == "/user":
		return
	case ctx.IsGet() && strings.HasPrefix(path, "/user/"):
		id := strings.TrimPrefix(path, "/user/")
		if !validToken(id, '0', '9') {
			ctx.SetStatusCode(fasthttp.StatusBadRequest)
			return
		}
		writeJSON(ctx, struct {
			ID string `json:"id"`
		}{id})
	case ctx.IsGet() && path == "/serialization":
		serialize(ctx)
	case ctx.IsPost() && path == "/deserialization":
		deserialize(ctx)
	case ctx.IsPost() && path == "/upload":
		upload(ctx)
	default:
		ctx.SetStatusCode(fasthttp.StatusNotFound)
	}
}

func validToken(s string, low, high byte) bool {
	if len(s) != 8 {
		return false
	}
	for i := 0; i < len(s); i++ {
		if s[i] < low || s[i] > high {
			return false
		}
	}
	return true
}

func writeJSON(ctx *fasthttp.RequestCtx, value any) {
	body, err := json.Marshal(value)
	if err != nil {
		ctx.SetStatusCode(fasthttp.StatusInternalServerError)
		return
	}
	ctx.SetContentType("application/json")
	ctx.Response.SetBodyRaw(body)
}

func serialize(ctx *fasthttp.RequestCtx) {
	args := ctx.QueryArgs()
	seed := string(args.Peek("seed"))
	if args.Len() != 1 || !validToken(seed, 'a', 'z') {
		ctx.SetStatusCode(fasthttp.StatusBadRequest)
		return
	}

	var items [100]struct {
		Seed string `json:"seed"`
	}
	for i := range items {
		items[i].Seed = seed
	}
	writeJSON(ctx, items)
}

func isJSON(contentType string) bool {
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

func parseID(raw jsontext.Value) (int, bool) {
	if raw.Kind() != jsontext.KindNumber {
		return 0, false
	}
	if id, err := strconv.Atoi(string(raw)); err == nil {
		return id, id >= 0 && id <= 1_000_000
	}

	// Accept integral decimals and exponents without rounding fractions to integers.
	n, ok := new(big.Rat).SetString(string(raw))
	if !ok || !n.IsInt() || !n.Num().IsInt64() {
		return 0, false
	}
	id := n.Num().Int64()
	return int(id), id >= 0 && id <= 1_000_000
}

func deserialize(ctx *fasthttp.RequestCtx) {
	if !isJSON(string(ctx.Request.Header.ContentType())) {
		ctx.SetStatusCode(fasthttp.StatusUnsupportedMediaType)
		return
	}
	var body struct {
		Items []struct {
			ID jsontext.Value `json:"id"`
		} `json:"items"`
	}
	if len(ctx.URI().QueryString()) != 0 || json.Unmarshal(ctx.PostBody(), &body) != nil || len(body.Items) != 100 {
		ctx.SetStatusCode(fasthttp.StatusBadRequest)
		return
	}

	checksum := 0
	for _, item := range body.Items {
		id, ok := parseID(item.ID)
		if !ok {
			ctx.SetStatusCode(fasthttp.StatusBadRequest)
			return
		}
		checksum += id
	}
	writeJSON(ctx, struct {
		Count    int `json:"count"`
		Checksum int `json:"checksum"`
	}{len(body.Items), checksum})
}
