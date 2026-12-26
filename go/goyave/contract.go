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

	"goyave.dev/goyave/v5"
)

// handleEmpty returns an empty 200 response for GET / and POST /user
func handleEmpty(response *goyave.Response, request *goyave.Request) {
	response.String(http.StatusOK, "")
}

// handleUser handles GET /user/{id}
// Validates the id is exactly 8 ASCII digits and returns it as JSON
func handleUser(response *goyave.Response, request *goyave.Request) {
	id := request.RouteParams["id"]
	if !validASCII(id, '0', '9') {
		response.String(http.StatusBadRequest, "")
		return
	}
	response.JSON(http.StatusOK, map[string]any{"id": id})
}

// handleSerialization handles GET /serialization?seed=abcdefgh
// Validates the seed query parameter and returns 100 objects
func handleSerialization(response *goyave.Response, request *goyave.Request) {
	// Parse query parameters manually to detect repeated names
	query, err := url.ParseQuery(request.URL().RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 {
		response.String(http.StatusBadRequest, "")
		return
	}

	seed := query.Get("seed")
	if !validASCII(seed, 'a', 'z') {
		response.String(http.StatusBadRequest, "")
		return
	}

	items := make([]map[string]any, 100)
	for i := range items {
		items[i] = map[string]any{"seed": seed}
	}
	response.JSON(http.StatusOK, items)
}

// handleDeserialization handles POST /deserialization
// Validates JSON body with items array and returns count + checksum
func handleDeserialization(response *goyave.Response, request *goyave.Request) {
	// Check Content-Type
	contentType := request.Header().Get("Content-Type")
	if !isJSONMediaType(contentType) {
		response.String(http.StatusUnsupportedMediaType, "")
		return
	}

	// Reject query parameters
	if request.URL().RawQuery != "" {
		response.String(http.StatusBadRequest, "")
		return
	}

	// Parse JSON body
	var body struct {
		Items []struct {
			ID json.RawMessage `json:"id"`
		} `json:"items"`
	}

	decoder := json.NewDecoder(request.Body())
	if err := decoder.Decode(&body); err != nil || len(body.Items) != 100 {
		response.String(http.StatusBadRequest, "")
		return
	}

	// Ensure no extra data after the JSON object
	var extra any
	if err := decoder.Decode(&extra); err != io.EOF {
		response.String(http.StatusBadRequest, "")
		return
	}

	// Validate each item and compute checksum
	var checksum int64
	for _, item := range body.Items {
		raw := string(item.ID)
		if len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) {
			response.String(http.StatusBadRequest, "")
			return
		}

		value, ok := new(big.Rat).SetString(raw)
		if !ok || !value.IsInt() || value.Sign() < 0 || value.Cmp(big.NewRat(1000000, 1)) > 0 {
			response.String(http.StatusBadRequest, "")
			return
		}
		checksum += value.Num().Int64()
	}

	response.JSON(http.StatusOK, map[string]any{
		"count":    100,
		"checksum": checksum,
	})
}

// handleUpload handles POST /upload
// Validates multipart form-data with a file field and returns file info
func handleUpload(response *goyave.Response, request *goyave.Request) {
	contentType := request.Header().Get("Content-Type")
	mediaType, params, err := mime.ParseMediaType(contentType)
	if err != nil {
		response.String(http.StatusUnsupportedMediaType, "")
		return
	}
	if mediaType != "multipart/form-data" {
		response.String(http.StatusUnsupportedMediaType, "")
		return
	}

	boundary := params["boundary"]
	if !validBoundary(boundary) {
		response.String(http.StatusBadRequest, "")
		return
	}

	reader, err := request.Request().MultipartReader()
	if err != nil {
		response.String(http.StatusBadRequest, "")
		return
	}

	var first, last *int
	var checksum string
	fileCount := 0

	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			response.String(http.StatusBadRequest, "")
			return
		}

		_, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil {
			part.Close()
			response.String(http.StatusBadRequest, "")
			return
		}

		name := fields["name"]
		filename, hasFilename := fields["filename"]

		if name == "file" {
			if !hasFilename {
				// Text field with name "file" is not allowed
				part.Close()
				response.String(http.StatusBadRequest, "")
				return
			}
			if filename != "" {
				fileCount++
				if fileCount > 1 {
					part.Close()
					response.String(http.StatusBadRequest, "")
					return
				}

				hash := sha256.New()
				buf := make([]byte, 32768)
				for {
					n, err := part.Read(buf)
					if n > 0 {
						if first == nil {
							v := int(buf[0])
							first = &v
						}
						v := int(buf[n-1])
						last = &v
						_, _ = hash.Write(buf[:n])
					}
					if err == io.EOF {
						break
					}
					if err != nil {
						part.Close()
						response.String(http.StatusBadRequest, "")
						return
					}
				}
				checksum = hex.EncodeToString(hash.Sum(nil))
			}
			// filename="" is an unselected file input, ignore it
		}

		if _, err := io.Copy(io.Discard, part); err != nil {
			part.Close()
			response.String(http.StatusBadRequest, "")
			return
		}
		part.Close()
	}

	if fileCount != 1 || checksum == "" {
		response.String(http.StatusBadRequest, "")
		return
	}

	response.JSON(http.StatusOK, map[string]any{
		"first_byte": first,
		"last_byte":  last,
		"checksum":   checksum,
	})
}

// validASCII checks if a string is exactly 8 characters of ASCII in [low, high]
func validASCII(value string, low, high byte) bool {
	if len(value) != 8 {
		return false
	}
	for i := 0; i < len(value); i++ {
		if value[i] < low || value[i] > high {
			return false
		}
	}
	return true
}

// isJSONMediaType checks if the content type is a valid JSON media type
func isJSONMediaType(contentType string) bool {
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

// validBoundary checks if a multipart boundary is valid
func validBoundary(boundary string) bool {
	if len(boundary) == 0 || len(boundary) > 70 || strings.HasSuffix(boundary, " ") {
		return false
	}
	const allowed = "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'()+_,-./:=? "
	for _, c := range boundary {
		if !strings.ContainsRune(allowed, c) {
			return false
		}
	}
	return true
}
