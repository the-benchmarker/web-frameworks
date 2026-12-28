package main

import "io"

type multipartBody struct {
	source        io.Reader
	finalBoundary string
	position      int
	matches       bool
}

func (body *multipartBody) Read(buffer []byte) (int, error) {
	n, err := body.source.Read(buffer)
	for _, char := range buffer[:n] {
		switch {
		case char == '\n':
			body.position = 0
			body.matches = true
		case !body.matches:
		case body.position < len(body.finalBoundary):
			if char == body.finalBoundary[body.position] {
				body.position++
			} else {
				body.matches = false
			}
		case char != ' ' && char != '\t' && char != '\r':
			body.matches = false
		}
	}
	if err == io.EOF && (!body.matches || body.position != len(body.finalBoundary)) {
		err = io.ErrUnexpectedEOF
	}
	return n, err
}
