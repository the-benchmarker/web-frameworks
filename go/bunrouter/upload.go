package main

import (
	"crypto/sha256"
	"encoding/hex"
	"io"
	"mime"
	"mime/multipart"
	"net/http"
	"strings"
)

func upload(w http.ResponseWriter, r *http.Request) {
	contentType := r.Header.Get("Content-Type")
	mediaType := strings.TrimSpace(strings.SplitN(contentType, ";", 2)[0])
	if !strings.EqualFold(mediaType, "multipart/form-data") {
		w.WriteHeader(http.StatusUnsupportedMediaType)
		return
	}
	_, params, err := mime.ParseMediaType(contentType)
	if err != nil || !validBoundary(params["boundary"]) {
		badRequest(w)
		return
	}
	// An EOF while parsing part headers is otherwise indistinguishable from a
	// completed multipart body. Preserve EOF only for a final boundary line.
	body := &multipartBody{source: r.Body, finalBoundary: "--" + params["boundary"] + "--", matches: true}
	reader := multipart.NewReader(body, params["boundary"])

	var first, last *byte
	var digest string
	fileFields := 0
	validFile := false
	for {
		part, err := reader.NextRawPart()
		if err == io.EOF {
			break
		}
		if err != nil {
			badRequest(w)
			return
		}

		_, disposition, err := mime.ParseMediaType(part.Header.Get("Content-Disposition"))
		if err != nil {
			badRequest(w)
			return
		}
		filename, hasFilename := disposition["filename"]
		if disposition["name"] == "file" && !(hasFilename && filename == "") {
			fileFields++
			if hasFilename {
				hash := sha256.New()
				buffer := make([]byte, 32*1024)
				for {
					n, readErr := part.Read(buffer)
					if n > 0 {
						if first == nil {
							value := buffer[0]
							first = &value
						}
						value := buffer[n-1]
						last = &value
						_, _ = hash.Write(buffer[:n])
					}
					if readErr == io.EOF {
						break
					}
					if readErr != nil {
						badRequest(w)
						return
					}
				}
				digest = hex.EncodeToString(hash.Sum(nil))
				validFile = true
			}
		}
		if _, err := io.Copy(io.Discard, part); err != nil {
			badRequest(w)
			return
		}
		_ = part.Close()
	}
	if fileFields != 1 || !validFile {
		badRequest(w)
		return
	}
	writeJSON(w, map[string]any{"first_byte": first, "last_byte": last, "checksum": digest})
}
