// Command nsgo-try is an NSGo app.
package main

import (
	"log/slog"

	"github.com/nsgo-dev/nsgo"
	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/icons/lucide"
	"github.com/nsgo-dev/nsgo/ui"
)

func Root(cx *core.Scope) core.Node {
	nav := base.NewNav(cx, "Main")
	urlsetting := core.NewSignal(cx, "")
	return nav.Stack(core.Style{FlexGrow: 1}, func(cx *core.Scope, route string, depth func() int) base.NavPage {
		switch route {
		case "Main":
			style := core.Style{
				Overflow: core.OverflowScroll,
			}
			switch cx.Env().OS() {
			case core.OSWeb:
				style.Borders = core.All(2)
				style.BorderColor = core.RGB(0x00000).Faded(0.2)
				style.MaxWidth = core.Pt(1280)
				style.MaxHeight = core.Pt(720)
			case core.OSWindows, core.OSMacOS:
				// style.MinWidth = core.Pt(480)
				// style.MinWidth = core.Pt(720)
				// style.MaxWidth = core.Pt(1280)
				// style.MaxHeight = core.Pt(720)
			}
			return ui.NavPage(cx, base.NavPage{
				Style: style,
				Title: "Main Page",
				Children: []core.Node{
					mainPage(cx, nav, urlsetting),
				},
			}, ui.NavHeader{
				Trailing: []core.Node{
					ui.Menu{
						Trigger: ui.Button{Icon: lucide.EllipsisVertical, Variant: ui.ButtonGhost},
						Children: []core.Node{
							ui.MenuItem{
								// switchTheme(cx),
								Text:     "Switch theme",
								Icon:     lucide.SunMoon,
								OnSelect: switchTheme(cx),
							},
							ui.MenuItem{Text: "Front", Icon: lucide.House, OnSelect: func() { nav.Push("Front") }},
						},
					},
				},
			})
		case "Setting":
			return settingInfo(cx, nav, urlsetting)
		case "TodoList2":
			return todoList2(cx, nav)
		case "Webview":
			return loadWebview(cx, nav, urlsetting)
		case "Diagram":
			return loadDiagram(cx, nav)
		case "CameraPreview":
			return cameraPreview(cx, nav)
		}
		return defaultFront(cx, nav)
	})
}

func switchTheme(cx *core.Scope) func() {
	return func() {
		appearance := core.AppearanceDark
		if cx.Dark() {
			appearance = core.AppearanceLight
		}
		cx.SetAppearance(appearance)
	}

}

func switchThemeButton(cx *core.Scope) core.Node {
	return ui.IconButton{Icon: lucide.SunMoon, Label: "Switch-Theme",
		Variant: ui.IconButtonRaised, OnPress: switchTheme(cx),
	}
}

func main() {
	slog.SetLogLoggerLevel(slog.LevelDebug)
	nsgo.Run(Root)
}
