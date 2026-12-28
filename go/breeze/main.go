package main

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"math/big"
	"mime"
	"runtime"
	"strings"

	"github.com/nelthaarion/breeze/v2"
	"github.com/nelthaarion/breeze/v2/gnetcfg"
)

func main() {
	router := breeze.NewRouter()
	empty := func(*breeze.Context) error { return nil }
	router.Handle(breeze.GET, "/", empty)
	router.Handle(breeze.POST, "/user", empty)
	router.Handle(breeze.GET, "/user/:id", user)
	router.Handle(breeze.GET, "/serialization", serialization)
	router.Handle(breeze.POST, "/deserialization", deserialization)
	router.Handle(breeze.POST, "/upload", upload)

	app := breeze.New(router, breeze.NewEventLoopWorkerPool(runtime.NumCPU()))
	app.SetPollYield(breeze.PollYieldNever)
	app.SetZeroCopyHeaders(true)
	app.SetMaxRequestBody(0)
	app.SetEngineConfig(gnetcfg.Config{ReusePort: true})

	_ = app.Run(3000, true)

}

func bad(ctx *breeze.Context) { ctx.Status(400) }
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
func user(ctx *breeze.Context) error {
	id := ctx.Param("id")
	if !valid(id, '0', '9') {
		bad(ctx)
		return nil
	}
	return ctx.JSON(map[string]string{"id": id})
}
func serialization(ctx *breeze.Context) error {
	q := ctx.Req.Query
	if len(q) != 1 || len(q["seed"]) != 1 || !valid(q.Get("seed"), 'a', 'z') {
		bad(ctx)
		return nil
	}
	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": q.Get("seed")}
	}
	return ctx.JSON(items)
}
func jsonType(value string) bool {
	t, _, err := mime.ParseMediaType(value)
	return err == nil && (t == "application/json" || t == "text/x-json" || t == "application/jsonrequest" || strings.HasSuffix(t, "+json"))
}
func deserialization(ctx *breeze.Context) error {
	if !jsonType(ctx.Req.Header["content-type"]) {
		ctx.Status(415)
		return nil
	}
	if len(ctx.Req.Query) != 0 {
		bad(ctx)
		return nil
	}
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}
	if json.Unmarshal(ctx.Req.Body, &body) != nil || len(body.Items) != 100 {
		bad(ctx)
		return nil
	}
	sum := int64(0)
	for _, item := range body.Items {
		v, ok := new(big.Rat).SetString(string(item.ID))
		if !ok || len(item.ID) == 0 || (item.ID[0] != '-' && (item.ID[0] < '0' || item.ID[0] > '9')) || !v.IsInt() || v.Sign() < 0 || v.Cmp(big.NewRat(1000000, 1)) > 0 {
			bad(ctx)
			return nil
		}
		sum += v.Num().Int64()
	}
	return ctx.JSON(map[string]int64{"count": 100, "checksum": sum})
}
func upload(ctx *breeze.Context) error {
	media, _, err := mime.ParseMediaType(ctx.Req.Header["content-type"])
	if err != nil || media != "multipart/form-data" {
		ctx.Status(415)
		return nil
	}
	files, fields, err := ctx.ParseMultipart(0)
	for _, value := range fields["file"] {
		if value != "" {
			bad(ctx)
			return nil
		}
	}
	list := files["file"]
	if err != nil || len(list) != 1 || list[0].Filename == "" {
		bad(ctx)
		return nil
	}
	data := list[0].Content
	hash := sha256.Sum256(data)
	var first, last *int
	if len(data) > 0 {
		a, b := int(data[0]), int(data[len(data)-1])
		first, last = &a, &b
	}
	return ctx.JSON(struct {
		First    *int   `json:"first_byte"`
		Last     *int   `json:"last_byte"`
		Checksum string `json:"checksum"`
	}{first, last, hex.EncodeToString(hash[:])})
}
