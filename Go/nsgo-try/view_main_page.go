package main

import (
	"fmt"
	"log/slog"
	"strings"
	"time"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/icons/lucide"
	"github.com/nsgo-dev/nsgo/mobile"
	"github.com/nsgo-dev/nsgo/ui"
)

func mainPage(cx *core.Scope, nav *base.Nav[string], urlsetting *core.Signal[string]) core.Node {
	colors := ui.ColorsOf(cx)
	draft := core.NewSignal(cx, "")
	showtxt := core.NewSignal(cx, "")
	fade := core.NewAnimatedValue(cx, 0)
	showDraft := func() {
		txt := strings.TrimSpace(draft.Get())
		if txt == "" {
			return
		}
		showtxt.Set(txt)
		draft.Set("")
		dur := 500 * time.Millisecond
		cfg := core.TimingConfig{
			Duration: dur,
			Easing:   core.Easing{Mode: core.EaseModeOut},
		}
		cx.StartAnimation(core.Timing(fade, 1, cfg), nil)
		cx.Post(func() {
			<-time.After(dur)
			cx.StartAnimation(core.Timing(fade, 0, cfg), nil)
		})
	}
	adders := []core.Node{
		ui.Input{
			Style:       core.Style{FlexGrow: 1},
			Placeholder: "What is the plan?",
			OnChange:    draft.Set,
			Value:       draft.Get,
			OnSubmit:    func(string) { showDraft() },
		},
		core.View{
			Style: core.Style{Width: core.Pct(20)},
			Children: []core.Node{
				ui.Button{Text: "Show", Icon: lucide.Antenna, OnPress: showDraft, TestID: "showbtn"},
			},
		},
	}
	addrow := core.View{
		Style:    core.Style{Direction: core.Row, Gap: 16},
		Children: adders,
	}
	showNotif := func() {
		cx.RequestNotificationPermission(func(p core.NotificationPermission) {
			if p == core.NotificationsGranted || p == core.NotificationsUnavailable {
				cx.ShowNotification(core.Notification{ID: "chat:42", Title: showtxt.Get(), Body: "Launch?"}, nil)
			} else {
				slog.Info("apparent no notifications granted:", "permission", p)
			}
		})
	}
	infoshow := core.View{
		Style: core.Style{
			Animated: &core.AnimatedStyle{Opacity: fade},
			FlexGrow: 1,
			// MinWidth: core.Pt(20),
		},
		Children: []core.Node{
			ui.Textf(showtxt.Get, 14, ui.Semibold, func() core.Color {
				return core.RGB(0xff0099)
			}),
		},
	}
	mobile.PlayHaptic(cx, mobile.HapticSelection)

	sizeSelect := core.NewSignal(cx, "")
	selectWidgets := ui.Select[string]{
		Options: []ui.Option[string]{
			{Value: "s", Label: "Small"},
			{Value: "m", Label: "Medium"},
			{Value: "l", Label: "Large"},
			{Value: "xl", Label: "Extra Large"},
		},
		Value:       sizeSelect.Get,
		OnChange:    sizeSelect.Set,
		Label:       "Size",
		Placeholder: "Select size",
		Style:       core.Style{Width: core.Pct(40)},
	}
	dlgt := core.NewSignal(cx, false)
	dlg := ui.Dialog{
		Open: dlgt.Get,
		OnOpenChange: func(open bool, reason base.Reason) {
			dlgt.Set(true)
		},
		OnClose: func() {
		},
		Title:       "Rename",
		Description: "The new name shows everywhere.",
		Children: []core.Node{
			core.View{
				Style: core.Style{
					Padding:    core.All(16),
					PaddingEnv: core.EnvEdges{Bottom: core.EnvKeyboard},
				},
				Children: []core.Node{ui.Input{Value: draft.Get, OnChange: draft.Set}},
			},
		},
		Footer: []core.Node{
			ui.Button{Text: "Cancel", Variant: ui.ButtonSecondary, OnPress: func() { dlgt.Set(false); draft.Set("") }},
			ui.Button{Text: "Save", OnPress: func() { dlgt.Set(false); showDraft() }},
		},
		NoCloseOnEscape:        false,
		NoCloseOnBackdropPress: false,
		Inset:                  0,
		Bare:                   false,
		Label:                  "",
		Role:                   0,
		TestID:                 "",
		Style: core.Style{
			Padding:    core.Symmetric(5, 20),
			PaddingEnv: core.EnvAll(core.EnvNone),
			Gap:        5,
		},
	}
	fromrgb := func(r, g, b uint) uint32 {
		h := uint32(0)
		h |= (uint32(r) << 8)
		h |= (uint32(g) << 16)
		h |= (uint32(b) << 24)
		return h
	}
	todos := core.View{Style: core.Style{Direction: core.Row}}
	txts := []core.Span{}
	for _, c := range "todos" {
		cl := uint32(1 * 255 / 26)
		var r, g, b uint
		switch c % 2 {
		case 0:
			r, g, b = uint(255-cl), 255, 255
		case 1:
			r, g, b = 255, uint(255-cl), 255
		case 2:
			r, g, b = 255, 255, uint(255-cl)
		}
		txts = append(txts, core.Span{
			Content: fmt.Sprintf("%c", c),
			Style: core.Style{
				FontSize: 28, FontWeight: ui.Bold,
				Background: core.Color(fromrgb(r, g, b)),
			},
		})
	}
	todos.Children = append(todos.Children, core.Text{Spans: txts})
	floathidden := core.NewSignal(cx, false)
	floatdur := 500 * time.Millisecond
	floating := core.View{
		StyleFunc: func() core.Style {
			display := core.DisplayNone
			if floathidden.Get() {
				display = core.DisplayFlex
				cx.Post(func() {
					<-time.After(3 * floatdur)
					floathidden.Set(false)
				})
			}
			pos := float32(10)
			if cx.Env().Desktop() {
				pos = 5
			}
			return core.Style{
				// Animated: &core.AnimatedStyle{Opacity: fade},
				Position: core.Absolute,
				Top:      core.Pct(pos),
				Right:    core.Pct(pos),
				ZIndex:   99,
				Display:  display,
			}
		},
		Children: []core.Node{
			ui.IconButton{
				Icon:    lucide.Galaxy,
				Variant: ui.IconButtonRaised,
				OnPress: func() {
					slog.Debug("IconFloating:OnPress")
					nav.Push("Setting")
				},
				Tint: func() core.Color {
					return core.RGB(0xfe3211)
				},
			},
		},
	}
	settinginfo := ui.Textf(urlsetting.Get, 14, ui.Regular, colors.Text)
	demoToast := selectToastType(cx)
	isShowAlert := core.NewSignal(cx, false)
	demoAlertDialog := ui.AlertDialog{
		Open:        isShowAlert.Get,
		Title:       "Really?",
		Description: "Please really confirm whether it's really",
		Actions: []ui.AlertAction{
			{
				Text:    "Yes, it's really.",
				Variant: ui.ButtonTinted,
				Role:    core.AlertDefault,
				Default: true,
				OnPress: func() {
					isShowAlert.Set(false)
				},
			},
		},
		Style: core.Style{},
	}
	// link2visit := core.NewSignal(cx, "")
	return core.View{
		Style: core.Style{
			FlexGrow: 1, FlexShrink: core.Shrink(1),
			// Padding:    core.Edges{Top: 15},
			PaddingEnv: core.EnvAll(core.EnvSafeArea),
			// Gap: 16,
			OverflowX: core.OverflowScroll,
			OverflowY: core.OverflowScroll,
			// Background: core.RGB(0xffffff),
		},
		OnPress: func(p core.PressEvent) {
			// slog.Info("OnPress main", "onpress-clicks", p.Clicks)
			if p.Clicks == 2 {
				if cx.Env().OS() == "android" {
					slog.Info("Double click in Android")
				}
				floathidden.Set(true)
			}
		},
		OnTouch: func() func(core.TouchEvent) {
			prevTouch := time.Time{}
			return func(te core.TouchEvent) {
				switch te.Phase {
				case core.TouchStart:
					return
				case core.TouchEnd:
					if prevTouch.After(time.Time{}) && time.Since(prevTouch) <= 500*time.Millisecond {
						floathidden.Set(true)
						return
					}
					prevTouch = time.Now()
					return
				}
			}
		}(),
		Children: []core.Node{
			floating,
			core.Scroll{
				// NoShrink: true,
				Style: core.Style{
					FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(10),
					// PaddingEnv: core.EnvAll(core.EnvSafeArea),
					Gap: 16,
					// OverflowX: core.OverflowScroll,
					// OverflowY: core.OverflowScroll,
					// Background: core.RGB(0xffffff),
				},
				Children: []core.Node{
					// todos,
					ui.Text("Todos", 28, ui.Bold, func() core.Color {
						return core.Color(core.GradientLinear)
					}),
					addrow,
					core.View{
						Style: core.Style{Direction: core.RowReverse, FlexGrow: 1, Gap: 8},
						Children: []core.Node{
							ui.Button{Text: "Notif?", Icon: lucide.Rocket, OnPress: showNotif, TestID: "notifbtn",
								Style: core.Style{Width: core.Pct(20)}},
							infoshow,
						},
					},
					selectWidgets,
					dlg,
					core.View{
						Style: core.Style{Width: core.Pct(40)},
						Children: []core.Node{
							ui.Button{Text: "Open Dialog", OnPress: func() { dlgt.Set(true) }},
						},
					},
					core.View{
						Style: core.Style{Direction: core.Row, Gap: 10},
						Children: []core.Node{
							ui.Text("Setting:", 14, ui.Semibold, colors.Text),
							settinginfo,
							core.View{
								StyleFunc: func() core.Style {
									display := core.DisplayNone
									if urlsetting.Get() != "" {
										display = core.DisplayFlex
									}
									return core.Style{Display: display}
								},
								Children: []core.Node{
									ui.IconButton{Icon: lucide.Copy, Variant: ui.IconButtonGhost, OnPress: func() {
										cx.SetClipboard(urlsetting.Get())
									}},
								},
							},
						},
					},
					demoToast[0],
					demoToast[1],
					ui.Link{
						Text: "https://example.com",
						Href: "https://example.com",
					},
					todoList(cx),
					ui.Link{
						Text:    "Go to TodoList 2",
						OnPress: func() { nav.Push("TodoList2") },
					},
					ui.Link{
						Text:    "Load webview from setting",
						OnPress: func() { nav.Push("Webview") },
					},
					ui.Link{
						Text:    "View rich markdown renderer and mermaid",
						OnPress: func() { nav.Push("Diagram") },
					},
					ui.Link{
						Text:    "Camera Preview",
						OnPress: func() { nav.Push("CameraPreview") },
					},
					ui.Link{Text: "Dummy to fill the screen for scroll"},
					ui.Link{Text: "Dummy to fill the screen for scroll"},
					ui.Link{Text: "Dummy to fill the screen for scroll"},
					ui.Link{Text: "Dummy to fill the screen for scroll"},
					ui.Link{Text: "Dummy to fill the screen for scroll"},
					core.View{
						Children: []core.Node{
							ui.Button{Text: "Show Alert Dialog", Icon: lucide.BadgeAlert,
								Style:   core.Style{MinWidth: core.Pct(20), MaxWidth: core.Pct(50)},
								OnPress: func() { isShowAlert.Set(true) },
							},
							demoAlertDialog,
						},
					},
					func() core.View {
						isShowSheet := core.NewSignal(cx, false)
						return core.View{
							Style: core.Style{AlignItems: core.AlignCenter},
							Children: []core.Node{
								ui.Button{Text: "Show sheet", Icon: lucide.Sheet,
									Style:   core.Style{MinWidth: core.Pct(20)},
									OnPress: func() { isShowSheet.Set(true) }},
								ui.Sheet{
									Open:    isShowSheet.Get,
									OnClose: func() { isShowSheet.Set(false) },
									Children: []core.Node{
										ui.Text("This is informational sheet, tap anywhere to close",
											32, core.FontWeightNormal, colors.Text),
									},
								},
							},
						}
					}(),
					// ui.Spacer{},
				},
			},
		},
	}
}

func selectToastType(cx *core.Scope) []core.Node {
	toasttype := core.NewSignal(cx, uint8(0))
	toast := ui.NewToaster(cx)
	return []core.Node{
		core.View{
			Style: core.Style{Direction: core.Row, Gap: 8},
			Children: []core.Node{
				ui.Button{
					Text:   "Show Toast",
					TestID: "show-main-toast",
					Style:  core.Style{Width: core.Pct(40)},
					OnPress: func() {
						slog.Debug("main:ui.Button:OnPress")
						toast.Show(ui.ToastContent{
							// ID:          "toast-main-info",
							Type:        ui.ToastType(toasttype.Get()),
							Title:       "Break Info",
							Description: "toast-info",
							Duration:    2 * time.Second,
						})
					},
				},
				ui.Select[uint8]{
					Options: []ui.Option[uint8]{
						{Value: 0, Label: "Plain"},
						{Value: 1, Label: "Info"},
						{Value: 2, Label: "Success"},
						{Value: 3, Label: "Warning"},
						{Value: 4, Label: "Error"},
					},
					Value: toasttype.Get,
					OnChange: func(value uint8) {
						toasttype.Set(value)
					},
					Placeholder: "Select toast type",
					Label:       "main-select-toast-type",
				},
			},
		},
		ui.Toasts{
			Toaster:    toast,
			Placement:  0,
			Reverse:    false,
			Swipe:      0,
			Inset:      0,
			CloseLabel: "main-toast-info-close",
			TestID:     "main-toast-info",
		},
	}
}
