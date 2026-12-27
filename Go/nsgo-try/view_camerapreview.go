package main

import (
	"image"
	"log/slog"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/camera"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

// func cameraPreview(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
// 	const thisF = "cameraPreview"
// 	slog.Debug(thisF, "permissions", core.Permissions())
// 	return ui.NavPage(cx, base.NavPage{
// 		Title: "Camera",
// 		Children: []core.Node{
// 			core.View{
// 				Style: core.Style{
// 					Direction: core.Row, FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(24),
// 					PaddingEnv: core.EnvAll(core.EnvSafeArea), Gap: 16,
// 				},
// 				Children: []core.Node{
// 					core.CameraPreview{
// 						Style:    core.Style{Height: core.Pct(100)},
// 						Mirrored: true,
// 						OnError: func(err error) {
// 							slog.Error(thisF, "error", err)
// 						},
// 					},
// 				},
// 			},
// 		},
// 	}, ui.NavHeader{
// 		OnBack:   func() { nav.Pop(1) },
// 		Trailing: []core.Node{switchThemeButton(cx)},
// 	})

// }

func cameraPreview(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	const thisF = "cameraPreview"
	slog.Debug(thisF, "permissions", core.Permissions())
	fr := core.NewSignalFunc(cx, camera.Frame{}, nil)
	stop := camera.Frames(cx, camera.Options{
		Facing: camera.FacingFront,
		Width:  1280,
		Height: 720,
		FPS:    30,
		Format: camera.FormatRGBA,
	}, func(f camera.Frame) {
		fr.Set(f)
	}, func(err error) {
		if err != nil {
			slog.Error(thisF, "error", err)
		}
	})
	return ui.NavPage(cx, base.NavPage{
		Title: "Camera",
		Children: []core.Node{
			core.View{
				Style: core.Style{
					Direction: core.Row, FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(24),
					PaddingEnv: core.EnvAll(core.EnvSafeArea), Gap: 16,
				},
				Children: []core.Node{
					core.Canvas{
						Style: core.Style{Height: core.Pct(100)},
						Draw: func(d *core.Drawing, size core.Size) {
							f := fr.Get()
							img := &image.RGBA{Pix: f.PlaneBytes(0), Rect: image.Rect(0, 0, int(size.Width), int(size.Height))}
							d.DrawImage(core.ImageSource{Pixels: img}, 0, 0)
						},
					},
				},
			},
		},
	}, ui.NavHeader{
		OnBack:   func() { stop(); nav.Pop(1) },
		Trailing: []core.Node{switchThemeButton(cx)},
	})

}
