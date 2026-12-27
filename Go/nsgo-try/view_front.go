package main

import (
	"fmt"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func defaultFront(cx *core.Scope, nav *base.Nav[string]) base.NavPage {

	colors := ui.ColorsOf(cx)
	infos := []core.Node{}
	env := cx.Env()
	for _, s := range []string{
		fmt.Sprintf("Is desktop: %t", env.Desktop()),
		fmt.Sprintf("Device name: %s", env.DeviceName()),
		fmt.Sprintf("Device model: %s", env.DeviceModel()),
		fmt.Sprintf("Locale: %s", env.Locale()),
		fmt.Sprintf("OS: %s", env.OS()),
		fmt.Sprintf("OS version: %s", env.OSVersion()),
		fmt.Sprintf("Can preview camera? %t", env.CanPreviewCamera()),
	} {
		infos = append(infos, ui.Text(s, 14, ui.Regular, colors.Text))
	}
	return ui.NavPage(cx, base.NavPage{
		Title:       "Front base",
		OnBackPress: func() { nav.Pop(1) },
		Children: []core.Node{
			core.View{
				Style: core.Style{Margin: core.All(10),
					PaddingEnv: core.EnvAll(core.EnvSafeArea)},
				Children: append(infos, ui.Textf(func() string {
					return fmt.Sprintf("Is dark theme? %t", cx.Dark())
				}, 14, ui.Regular, colors.Text)),
			},
		},
	}, ui.NavHeader{
		OnBack:    func() { nav.Pop(1) },
		BackLabel: "Main",
		Trailing: []core.Node{
			switchThemeButton(cx),
		},
	})
}
