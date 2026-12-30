//go:build !darwin

package main

import (
	"image"
	"log/slog"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/camera"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func cameraPreview(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	const thisF = "cameraPreview-darwin"
	slog.Debug(thisF, "permissions", core.Permissions(), "stream-supported", camera.Supported(cx))
	var (
		did  camera.Device
		stop func()
	)
	x, y := 1280, 720
	pixels := image.NewRGBA(image.Rect(0, 0, x, y))
	version := core.NewSignal(cx, 0)
	camera.Devices(cx, func(d []camera.Device, err error) {
		if err != nil {
			slog.Error(thisF, "error-devices", err)
			return
		}
		slog.Debug(thisF, "devices", d)
		if len(d) > 0 {
			did = d[0]
		}
		options := camera.Options{
			Device: did.ID,
			Facing: did.Facing,
			Width:  1280,
			Height: 720,
			FPS:    30,
			Format: camera.FormatRGBA,
		}
		envos := cx.Env().OS()
		if envos == core.OSAndroid || envos == core.OSIOS {
			options.Facing = camera.FacingFront
		}
		stop = camera.Frames(cx, options, func(f camera.Frame) {
			cx.Post(func() {
				src := f.PlaneBytes(0)
				for i := range y {
					copy(pixels.Pix[i*pixels.Stride:i*pixels.Stride+x*4],
						src[i*f.Stride:i*f.Stride+x*4])
				}
				version.Set(version.Get() + 1)
			})
		}, func(err error) {
			if err != nil {
				slog.Error(thisF, "error", err)
			}
		})
	})
	if stop != nil {
		slog.Debug(thisF, "stop", "run here")
		defer stop()
	}
	return ui.NavPage(cx, base.NavPage{
		Title: "Camera",
		Children: []core.Node{
			core.Scroll{
				Children: []core.Node{
					core.Image{
						ResizeMode: core.Cover,
						SourceFunc: func() core.ImageSource {
							return core.ImageSource{
								Pixels:  pixels,
								Version: uint64(version.Get()),
							}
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
