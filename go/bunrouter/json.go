package main

import (
	"encoding/json"
	"io"
	"math/big"
	"mime"
	"net/http"
	"net/url"
)

func serialization(w http.ResponseWriter, r *http.Request) {
	query, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 || !asciiRange(query["seed"][0], 'a', 'z') {
		badRequest(w)
		return
	}

	items := make([]map[string]string, 100)
	for i := range items {
		items[i] = map[string]string{"seed": query["seed"][0]}
	}
	writeJSON(w, items)
}

func deserialization(w http.ResponseWriter, r *http.Request) {
	mediaType, _, err := mime.ParseMediaType(r.Header.Get("Content-Type"))
	if err != nil || !isJSON(mediaType) {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	if r.URL.RawQuery != "" {
		badRequest(w)
		return
	}

	decoder := json.NewDecoder(r.Body)
	var body map[string]json.RawMessage
	var trailing json.RawMessage
	if decoder.Decode(&body) != nil || decoder.Decode(&trailing) != io.EOF {
		badRequest(w)
		return
	}

	var items []map[string]json.RawMessage
	if json.Unmarshal(body["items"], &items) != nil || len(items) != 100 {
		badRequest(w)
		return
	}

	var checksum int64
	for _, item := range items {
		raw := item["id"]
		if len(raw) == 0 || !((raw[0] >= '0' && raw[0] <= '9') || raw[0] == '-') {
			badRequest(w)
			return
		}
		id, ok := new(big.Rat).SetString(string(raw))
		if !ok || !id.IsInt() || id.Sign() < 0 || !id.Num().IsInt64() || id.Num().Int64() > 1_000_000 {
			badRequest(w)
			return
		}
		checksum += id.Num().Int64()
	}
	writeJSON(w, map[string]int64{"count": 100, "checksum": checksum})
}
