package main

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"io"
	"mime"
	"mime/multipart"
	"strings"

	"github.com/valyala/fasthttp"
)

type uploadResult struct {
	FirstByte *byte  `json:"first_byte"`
	LastByte  *byte  `json:"last_byte"`
	Checksum  string `json:"checksum"`
}

func upload(ctx *fasthttp.RequestCtx) {
	contentType := string(ctx.Request.Header.ContentType())
	mediaType, _, _ := strings.Cut(contentType, ";")
	if !strings.EqualFold(strings.TrimSpace(mediaType), "multipart/form-data") {
		ctx.SetStatusCode(fasthttp.StatusUnsupportedMediaType)
		return
	}

	// Reader accepts arbitrary delimiters. SetBoundary enforces RFC 2046.
	_, params, err := mime.ParseMediaType(contentType)
	boundary := params["boundary"]
	var validator multipart.Writer
	if err != nil || validator.SetBoundary(boundary) != nil {
		ctx.SetStatusCode(fasthttp.StatusBadRequest)
		return
	}

	result, ok := readUpload(ctx.PostBody(), boundary)
	if !ok {
		ctx.SetStatusCode(fasthttp.StatusBadRequest)
		return
	}
	writeJSON(ctx, result)
}

func readUpload(body []byte, boundary string) (*uploadResult, bool) {
	reader := multipart.NewReader(bytes.NewReader(body), boundary)
	var result *uploadResult
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			// Truncated headers on a trailing part can also produce io.EOF.
			return result, result != nil && hasClosingBoundary(body, boundary)
		}
		if err != nil {
			return nil, false
		}
		if part.FormName() != "file" {
			continue
		}
		if part.FileName() == "" {
			// Only an explicit filename="" is an unselected file input.
			_, params, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
			if _, present := params["filename"]; err != nil || !present {
				return nil, false
			}
			continue
		}
		if result != nil {
			return nil, false
		}
		result, err = hashUpload(part)
		if err != nil {
			return nil, false
		}
	}
}

// hasClosingBoundary accepts an optional MIME epilogue after the closing line.
func hasClosingBoundary(body []byte, boundary string) bool {
	closing := []byte("--" + boundary + "--")
	for start := 0; start < len(body); {
		offset := bytes.Index(body[start:], closing)
		if offset < 0 {
			return false
		}
		offset += start
		rest := bytes.TrimLeft(body[offset+len(closing):], " \t")
		if (offset == 0 || body[offset-1] == '\n') &&
			(len(rest) == 0 || rest[0] == '\n' || bytes.HasPrefix(rest, []byte("\r\n"))) {
			return true
		}
		start = offset + len(closing)
	}
	return false
}

func hashUpload(file io.Reader) (*uploadResult, error) {
	hash := sha256.New()
	result := &uploadResult{}
	var buf [4096]byte
	var first, last byte
	for {
		n, err := file.Read(buf[:])
		if n > 0 {
			if result.FirstByte == nil {
				first = buf[0]
				result.FirstByte, result.LastByte = &first, &last
			}
			last = buf[n-1]
			hash.Write(buf[:n])
		}
		if err == io.EOF {
			result.Checksum = hex.EncodeToString(hash.Sum(nil))
			return result, nil
		}
		if err != nil {
			return nil, err
		}
	}
}
