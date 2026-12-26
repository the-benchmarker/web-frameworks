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

	"github.com/aerogo/aero"
)

type deserializationResponse struct {
	Count    int   `json:"count"`
	Checksum int64 `json:"checksum"`
}

type uploadResponse struct {
	First    *int   `json:"first_byte"`
	Last     *int   `json:"last_byte"`
	Checksum string `json:"checksum"`
}

func user(ctx aero.Context) error {
	// Aero routes against net/http's decoded URL.Path. Unescaping ctx.Get
	// again would incorrectly accept doubly encoded path parameters.
	id := ctx.Get("id")
	if !validASCII(id, '0', '9') {
		return badRequest(ctx)
	}
	return ctx.JSON(struct {
		ID string `json:"id"`
	}{ID: id})
}

func serialization(ctx aero.Context) error {
	// Aero does not expose RawQuery. The internal request is necessary here
	// to detect repeated names before values are collapsed by Query().
	query, err := url.ParseQuery(ctx.Request().Internal().URL.RawQuery)
	if err != nil || len(query) != 1 || len(query["seed"]) != 1 ||
		!validASCII(query["seed"][0], 'a', 'z') {
		return badRequest(ctx)
	}

	seed := query["seed"][0]
	items := make([]struct {
		Seed string `json:"seed"`
	}, 100)
	for i := range items {
		items[i].Seed = seed
	}
	return ctx.JSON(items)
}

func deserialization(ctx aero.Context) error {
	body := ctx.Request().Body().Reader()
	if body != nil {
		defer drainAndClose(body)
	}

	if !jsonType(ctx.Request().Header("Content-Type")) {
		return unsupportedMediaType(ctx)
	}
	if ctx.Request().Internal().URL.RawQuery != "" {
		return badRequest(ctx)
	}
	if body == nil {
		return badRequest(ctx)
	}

	var object map[string]json.RawMessage
	decoder := json.NewDecoder(body)
	var extra json.RawMessage
	if err := decoder.Decode(&object); err != nil || decoder.Decode(&extra) != io.EOF {
		return badRequest(ctx)
	}

	var items []map[string]json.RawMessage
	if err := json.Unmarshal(object["items"], &items); err != nil || len(items) != 100 {
		return badRequest(ctx)
	}

	var checksum int64
	for _, item := range items {
		rawID, ok := item["id"]
		if !ok {
			return badRequest(ctx)
		}
		id, ok := integralID(rawID)
		if !ok {
			return badRequest(ctx)
		}
		checksum += id
	}
	return ctx.JSON(deserializationResponse{Count: len(items), Checksum: checksum})
}

func upload(ctx aero.Context) error {
	body := ctx.Request().Body().Reader()
	if body != nil {
		defer drainAndClose(body)
	}

	contentType := ctx.Request().Header("Content-Type")
	mediaType, params, err := mime.ParseMediaType(contentType)
	if err != nil {
		// A malformed parameter on an otherwise multipart/form-data media
		// type is a bad request, not an unsupported media type.
		if isMultipartFormData(contentType) {
			return badRequest(ctx)
		}
		return unsupportedMediaType(ctx)
	}
	if mediaType != "multipart/form-data" {
		return unsupportedMediaType(ctx)
	}
	boundary := params["boundary"]
	if !validBoundary(boundary) || body == nil {
		return badRequest(ctx)
	}

	trackedBody := &multipartBody{
		source:        body,
		finalBoundary: "--" + boundary + "--",
		matches:       true,
	}
	reader := multipart.NewReader(trackedBody, boundary)
	var result uploadResponse
	selectedFiles := 0

	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			// mime/multipart can also return EOF while reading truncated
			// part headers. Only a real final boundary completes the body.
			if !trackedBody.finalSeen {
				return badRequest(ctx)
			}
			break
		}
		if err != nil {
			return badRequest(ctx)
		}

		disposition, fields, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil || disposition != "form-data" || fields["name"] == "" {
			_ = part.Close()
			return badRequest(ctx)
		}

		filename, hasFilename := fields["filename"]
		if fields["name"] == "file" {
			if !hasFilename {
				// A text field cannot supply the uploaded file.
				_ = part.Close()
				return badRequest(ctx)
			}
			if filename != "" {
				selectedFiles++
				if selectedFiles != 1 {
					_ = part.Close()
					return badRequest(ctx)
				}
				if err := readUpload(part, &result); err != nil {
					_ = part.Close()
					return badRequest(ctx)
				}
			}
			// filename="" is an unselected file input and is ignored.
		}

		if _, err := io.Copy(io.Discard, part); err != nil {
			_ = part.Close()
			return badRequest(ctx)
		}
		if err := part.Close(); err != nil {
			return badRequest(ctx)
		}
	}

	if selectedFiles != 1 || result.Checksum == "" {
		return badRequest(ctx)
	}
	return ctx.JSON(result)
}

func badRequest(ctx aero.Context) error {
	ctx.SetStatus(http.StatusBadRequest)
	return ctx.String("")
}

func unsupportedMediaType(ctx aero.Context) error {
	ctx.SetStatus(http.StatusUnsupportedMediaType)
	return ctx.String("")
}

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

func jsonType(value string) bool {
	mediaType, _, err := mime.ParseMediaType(value)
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

func integralID(raw json.RawMessage) (int64, bool) {
	if len(raw) == 0 || (raw[0] != '-' && (raw[0] < '0' || raw[0] > '9')) {
		return 0, false
	}
	value, ok := new(big.Rat).SetString(string(raw))
	if !ok || !value.IsInt() || value.Sign() < 0 || !value.Num().IsInt64() {
		return 0, false
	}
	id := value.Num().Int64()
	if id > 1_000_000 {
		return 0, false
	}
	return id, true
}

func isMultipartFormData(value string) bool {
	mediaType, _, _ := strings.Cut(value, ";")
	return strings.EqualFold(strings.TrimSpace(mediaType), "multipart/form-data")
}

func validBoundary(value string) bool {
	if len(value) == 0 || len(value) > 70 || value[len(value)-1] == ' ' {
		return false
	}
	const allowed = "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'()+_,-./:=? "
	for i := 0; i < len(value); i++ {
		if !strings.ContainsRune(allowed, rune(value[i])) {
			return false
		}
	}
	return true
}

func readUpload(part *multipart.Part, result *uploadResponse) error {
	hash := sha256.New()
	buffer := make([]byte, 32*1024)
	for {
		n, err := part.Read(buffer)
		if n > 0 {
			if result.First == nil {
				first := int(buffer[0])
				result.First = &first
			}
			last := int(buffer[n-1])
			result.Last = &last
			_, _ = hash.Write(buffer[:n])
		}
		if err == io.EOF {
			result.Checksum = hex.EncodeToString(hash.Sum(nil))
			return nil
		}
		if err != nil {
			return err
		}
	}
}

// multipartBody observes multipart framing without changing the errors
// returned by the request body. In particular, it lets the upload handler
// distinguish a final boundary from an EOF in truncated part headers.
type multipartBody struct {
	source        io.Reader
	finalBoundary string
	position      int
	matches       bool
	finalSeen     bool
}

func (body *multipartBody) Read(buffer []byte) (int, error) {
	n, err := body.source.Read(buffer)
	for _, char := range buffer[:n] {
		if char == '\n' {
			if body.matches && body.position == len(body.finalBoundary) {
				body.finalSeen = true
			}
			body.position = 0
			body.matches = true
			continue
		}
		if !body.matches {
			continue
		}
		if body.position < len(body.finalBoundary) {
			if char == body.finalBoundary[body.position] {
				body.position++
			} else {
				body.matches = false
			}
			continue
		}
		if char != ' ' && char != '\t' && char != '\r' {
			body.matches = false
		}
	}
	if err == io.EOF && body.matches && body.position == len(body.finalBoundary) {
		body.finalSeen = true
	}
	return n, err
}

// Consume unread bytes before closing so a validation error does not force
// the HTTP server to discard the connection.
func drainAndClose(body io.ReadCloser) {
	_, _ = io.Copy(io.Discard, body)
	_ = body.Close()
}
