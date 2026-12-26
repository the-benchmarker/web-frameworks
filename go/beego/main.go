package main

import (
	"github.com/beego/beego/v2/core/logs"
	beego "github.com/beego/beego/v2/server/web"
	"github.com/beego/beego/v2/server/web/context"
)

func main() {
	beego.BConfig.EnableGzip = false
	beego.BConfig.Log.AccessLogs = false
	logs.SetLevel(logs.LevelEmergency - 1)
	beego.Get("/", empty)
	beego.Post("/user", empty)
	beego.Get("/user/:id", user)
	beego.Get("/serialization", serialization)
	beego.Post("/deserialization", deserialization)
	beego.Post("/upload", upload)
	beego.Run(":3000")
}

func empty(*context.Context) {}
