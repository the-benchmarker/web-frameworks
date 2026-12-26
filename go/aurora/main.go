package main

import (
	"net/http"

	"gitee.com/aurora-engine/aurora"
	"go.uber.org/zap"
)

func main() {
	engine := aurora.New(aurora.Logger(zap.NewNop()))
	engine.Port = "3000"
	_ = aurora.Run(&Server{engine})
}

func empty(http.ResponseWriter, *http.Request) {}
