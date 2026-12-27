package main

import (
	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/icons/lucide"
	"github.com/nsgo-dev/nsgo/ui"
)

func settingInfo(cx *core.Scope, nav *base.Nav[string], url *core.Signal[string]) base.NavPage {
	return ui.NavPage(cx, base.NavPage{
		Title: "Setting",
		Children: []core.Node{
			core.View{
				Style: core.Style{
					Direction: core.Row, FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(24),
					PaddingEnv: core.EnvAll(core.EnvSafeArea), Gap: 16,
				},
				Children: []core.Node{
					ui.Input{
						Style:       core.Style{FlexGrow: 1},
						Placeholder: "Set the url target?",
						OnChange:    url.Set,
						Value:       url.Get,
						OnSubmit:    func(string) { nav.Pop(1) },
					},
					core.View{
						Style: core.Style{Width: core.Pct(20)},
						Children: []core.Node{
							ui.Button{Text: "Set", Icon: lucide.Plus, OnPress: func() { nav.Pop(1) }, TestID: "setbtn"},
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
