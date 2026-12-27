package main

import (
	"log/slog"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func cameraPreview(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	const thisF = "cameraPreview"
	slog.Debug(thisF, "permissions", core.Permissions())
	return ui.NavPage(cx, base.NavPage{
		Title: "Camera",
		Children: []core.Node{
			core.View{
				Style: core.Style{
					Direction: core.Row, FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(24),
					PaddingEnv: core.EnvAll(core.EnvSafeArea), Gap: 16,
				},
				Children: []core.Node{
					core.CameraPreview{
						Style:    core.Style{Height: core.Pct(100)},
						Mirrored: true,
						OnError: func(err error) {
							slog.Error(thisF, "error", err)
						},
					},
				},
			},
		},
	}, ui.NavHeader{
		OnBack:   func() { nav.Pop(1) },
		Trailing: []core.Node{switchThemeButton(cx)},
	})

}
