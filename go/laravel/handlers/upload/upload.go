package upload

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"io"
	"mime"
	"mime/multipart"
	"net/http"
	"strings"

	"go.laravel.com/web"
)

// RequireMultipart rejects a request that does not carry a well-formed
// multipart body. The framework reads the body before the route runs, and it
// reads the end of a truncated part as the end of the body, so the body is
// checked here.
var RequireMultipart web.Middleware = web.MiddlewareFunc(func(r *web.Request, next web.Next) *web.Response {
	contentType := r.Header.Get("Content-Type")
	if mediaType(contentType) != "multipart/form-data" {
		return web.Abort(http.StatusUnsupportedMediaType)
	}

	boundary, ok := boundaryOf(contentType)
	if !ok {
		return web.Abort(http.StatusBadRequest)
	}

	raw, err := io.ReadAll(r.Body)
	if err != nil {
		return web.Fail(err)
	}

	// The framework reads the body again, to save the upload in a temporary
	// file.
	r.Body = io.NopCloser(bytes.NewReader(raw))

	if !complete(raw, boundary) {
		return web.Abort(http.StatusBadRequest)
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

// boundaryOf returns the boundary of a multipart content type.
func boundaryOf(contentType string) (string, bool) {
	_, params, err := mime.ParseMediaType(contentType)
	if err != nil {
		return "", false
	}

	boundary, ok := params["boundary"]

	return boundary, ok && boundary != ""
}

// complete reports whether the body is a whole multipart body. The body
// has to end with the closing delimiter: the multipart reader returns the
// same end of file for a part that was cut short, and the framework reads
// that as a body that ended where it should.
func complete(raw []byte, boundary string) bool {
	reader := multipart.NewReader(bytes.NewReader(raw), boundary)

	for {
		part, err := reader.NextPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			return false
		}

		part.Close()
	}

	closing := []byte("--" + boundary + "--")

	return bytes.HasSuffix(bytes.TrimRight(raw, " \t\r\n"), closing)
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
