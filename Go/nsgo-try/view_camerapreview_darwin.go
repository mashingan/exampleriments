//go:build darwin

package main

import (
	"log/slog"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/camera"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func cameraPreview(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	const thisF = "cameraPreview"
	slog.Debug(thisF, "permissions", core.Permissions(), "stream-supported", camera.Supported(cx))
	return ui.NavPage(cx, base.NavPage{
		Title: "Camera",
		Children: []core.Node{
			core.CameraPreview{
				Mirrored: true,
				Style:    core.Style{Width: core.Pct(100), Height: core.Pct(100)},
				OnError:  func(err error) { slog.Error(thisF, "error", err) },
			},
		},
	}, ui.NavHeader{
		OnBack:   func() { nav.Pop(1) },
		Trailing: []core.Node{switchThemeButton(cx)},
	})

}
