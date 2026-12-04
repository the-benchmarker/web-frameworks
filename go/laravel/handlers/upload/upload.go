package upload

import (
	"crypto/sha256"
	"encoding/hex"
	"io"
	"net/http"
	"strings"

	"go.laravel.com/web"
)

// RequireMultipart rejects a request that does not carry a multipart body.
// The framework reads the body before the route runs, so the media type is
// checked by middleware to answer 415 instead of a parse error.
var RequireMultipart web.Middleware = web.MiddlewareFunc(func(r *web.Request, next web.Next) *web.Response {
	if mediaType(r.Header.Get("Content-Type")) != "multipart/form-data" {
		return web.Abort(http.StatusUnsupportedMediaType)
	}

	return next(r)
})

type form struct {
	File []*web.Upload `json:"file"`
}

type response struct {
	FirstByte *int   `json:"first_byte"`
	LastByte  *int   `json:"last_byte"`
	Checksum  string `json:"checksum"`
}

// Store answers the route that hashes an uploaded file.
func Store(r *web.Request) *web.Response {
	var input form
	if err := r.BindInto(&input); err != nil {
		return web.Abort(http.StatusBadRequest)
	}

	// The scenario requires exactly one part named file, and it must be an
	// uploaded file. A part without a filename is a text field, and a part
	// with an empty filename is an unselected file input, which the
	// framework leaves out.
	if len(input.File) != 1 {
		return web.Abort(http.StatusBadRequest)
	}

	file, err := input.File[0].Open()
	if err != nil {
		return web.Abort(http.StatusBadRequest)
	}
	defer file.Close()

	hash := sha256.New()
	bytes := &sampler{reader: file}
	if _, err := io.Copy(hash, bytes); err != nil {
		return web.Abort(http.StatusBadRequest)
	}

	res := response{Checksum: hex.EncodeToString(hash.Sum(nil))}
	if bytes.size > 0 {
		first, last := bytes.first, bytes.last
		res.FirstByte = &first
		res.LastByte = &last
	}

	return web.JSON(res)
}

// mediaType returns the media type of a content type, without its
// parameters.
func mediaType(contentType string) string {
	base, _, _ := strings.Cut(contentType, ";")

	return strings.ToLower(strings.TrimSpace(base))
}

// sampler records the first and the last byte of the stream it reads.
type sampler struct {
	reader io.Reader
	first  int
	last   int
	size   int64
}

func (s *sampler) Read(p []byte) (int, error) {
	n, err := s.reader.Read(p)
	if n > 0 {
		if s.size == 0 {
			s.first = int(p[0])
		}

		s.last = int(p[n-1])
		s.size += int64(n)
	}

	return n, err
}
