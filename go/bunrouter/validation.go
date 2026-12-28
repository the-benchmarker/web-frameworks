package main

import (
	"encoding/json"
	"net/http"
	"strings"
)

func asciiRange(value string, low, high byte) bool {
	if len(value) != 8 {
		return false
	}
	for i := range len(value) {
		if value[i] < low || value[i] > high {
			return false
		}
	}
	return true
}

func isJSON(mediaType string) bool {
	return mediaType == "application/json" || mediaType == "application/jsonrequest" ||
		mediaType == "text/x-json" || strings.HasSuffix(mediaType, "+json")
}

func validBoundary(boundary string) bool {
	if len(boundary) == 0 || len(boundary) > 70 || boundary[len(boundary)-1] == ' ' {
		return false
	}
	for i := range len(boundary) {
		c := boundary[i]
		if !((c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') ||
			(c >= 'a' && c <= 'z') || strings.ContainsRune("'()+_,.-/:=? ", rune(c))) {
			return false
		}
	}
	return true
}

func writeJSON(w http.ResponseWriter, value any) {
	w.Header().Set("Content-Type", "application/json")
	_ = json.NewEncoder(w).Encode(value)
}

func badRequest(w http.ResponseWriter) {
	w.WriteHeader(http.StatusBadRequest)
}
