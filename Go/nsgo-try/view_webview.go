package main

import (
	"strings"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func loadWebview(cx *core.Scope, nav *base.Nav[string], url *core.Signal[string]) base.NavPage {
	webnav := []core.WebNavigation{}
	urlview := core.NewSignal(cx, url.Get())
	equalurl := func(str1, str2 string) bool {
		if strings.EqualFold(str1, str2) {
			return true
		}
		_, lurl, _ := strings.Cut(str1, "://")
		_, wurl, _ := strings.Cut(str2, "://")
		if strings.EqualFold(strings.TrimSuffix(lurl, "/"), strings.TrimSuffix(wurl, "/")) {
			return true
		}
		return false
	}
	onback := func() {
		if len(webnav) <= 0 {
			nav.Pop(1)
			return
		}
		last := len(webnav) - 1
		wn := webnav[last]
		webnav = webnav[:last]
		for equalurl(wn.URL, url.Get()) {
			lenw := len(webnav)
			if lenw <= 0 {
				nav.Pop(1)
				return
			}
			wn = webnav[lenw-1]
			webnav = webnav[:lenw-1]
		}
		url.Set(wn.URL)
		urlview.Set(wn.URL)
	}
	paddingstyle := core.Style{}
	if !cx.Env().Desktop() {
		paddingstyle = core.Style{
			Padding:    core.Edges{Top: 30},
			PaddingEnv: core.EnvAll(core.EnvSafeArea),
		}
	}
	return ui.NavPage(cx, base.NavPage{
		// Title: fmt.Sprintf("URL: %s", url.Get()),
		Style:       paddingstyle,
		OnBackPress: onback,
		Children: []core.Node{
			core.View{
				Style: core.Style{Gap: 16,
					Height: core.Pct(100),
				},
				Children: []core.Node{
					core.WebView{
						Style: core.Style{FlexGrow: 1,
							Padding:    core.Edges{Top: 20},
							PaddingEnv: core.EnvAll(core.EnvSafeArea)},
						SourceFunc: func() core.WebSource { return core.WebSrc(url.Get()) },
						OnNavigationStateChange: func(wn core.WebNavigation) {
							if wn.Loading {
								return
							}
							if len(webnav) > 0 {
								lastwn := webnav[len(webnav)-1]
								if equalurl(lastwn.URL, wn.URL) {
									return
								}
							}
							webnav = append(webnav, wn)
							url.Set(wn.URL)
							urlview.Set(wn.URL)
						},
						// Source: core.WebSrc(url.Get()),
					},
				},
			},
		},
	}, ui.NavHeader{
		OnBack: onback,
		// Leading: []core.Node{
		// 	ui.IconButton{Icon: lucide.Globe, Variant: ui.IconButtonRaised, Label: "URL"},
		// },
		Trailing: []core.Node{
			ui.Input{
				Value: urlview.Get,
				Style: core.Style{FlexGrow: 1},
				OnSubmit: func(text string) {
					url.Set(text)
					urlview.Set(text)
				},
				OnChange: urlview.Set,
			},
			switchThemeButton(cx),
		},
	})

}
