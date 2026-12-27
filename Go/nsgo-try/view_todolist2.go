package main

import (
	"fmt"
	"strings"

	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/icons/lucide"
	"github.com/nsgo-dev/nsgo/ui"
)

func todoList2(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	type todo struct {
		id   int
		text string
		done bool
	}
	items := core.NewSignalFunc(cx, []todo{}, nil)
	draft := core.NewSignal(cx, "")
	nextID := core.NewSignal(cx, 1)
	colors := ui.ColorsOf(cx)

	add := func() {
		text := strings.TrimSpace(draft.Get())
		if text == "" {
			return
		}
		id := nextID.Get()
		nextID.Set(id + 1)
		items.Update(func(list []todo) []todo {
			return append(list, todo{id: id, text: text})
		})
		draft.Set("")
	}
	setDone := func(id int, done bool) {
		items.Update(func(list []todo) []todo {
			next := append([]todo(nil), list...)
			for i := range next {
				if next[i].id == id {
					next[i].done = done
				}
			}
			return next
		})
	}
	remove := func(id int) {
		items.Update(func(list []todo) []todo {
			out := list[:0:0]
			for _, it := range list {
				if it.id != id {
					out = append(out, it)
				}
			}
			return out
		})
	}
	left := func() int {
		n := 0
		for _, it := range items.Get() {
			if !it.done {
				n++
			}
		}
		return n
	}

	return ui.NavPage(cx, base.NavPage{
		Title: "Todo Example",
		Children: []core.Node{
			core.View{
				Style: core.Style{FlexGrow: 1, FlexShrink: core.Shrink(1), Padding: core.All(24), PaddingEnv: core.EnvAll(core.EnvSafeArea), Gap: 16},
				StyleFunc: func() core.Style {
					return core.Style{Background: colors.Background()}
				},
				Children: []core.Node{
					ui.Text("Todos", 28, ui.Bold, colors.Text),
					core.View{Style: core.Style{Direction: core.Row, Gap: 8}, Children: []core.Node{
						ui.Input{Value: draft.Get, OnChange: draft.Set, Placeholder: "What needs doing?",
							OnSubmit: func(string) { add() }, TestID: "draft", Style: core.Style{FlexGrow: 1}},
						ui.Button{Text: "Add", Icon: lucide.Plus, OnPress: add, TestID: "add"},
					}},
					ui.Textf(func() string { return fmt.Sprintf("%d left", left()) }, 13, ui.Regular, colors.Muted),
					core.List{
						Count:         func() int { return len(items.Get()) },
						Key:           func(i int) any { return items.Get()[i].id },
						EstimatedSize: 44,
						Style:         core.Style{FlexGrow: 1},
						Empty:         ui.Text("Nothing yet. Add one above.", 13, ui.Regular, colors.Muted),
						Row: func(cx *core.Scope, row core.ListRow) core.Node {
							index := row.Index()
							it := items.Get()[index]
							return core.View{Style: core.Style{Direction: core.Row, AlignItems: core.AlignCenter, Gap: 8, Padding: core.Symmetric(8, 0)},
								Children: []core.Node{
									ui.Checkbox{
										Checked: func() bool {
											for _, x := range items.Get() {
												if x.id == it.id {
													return x.done
												}
											}
											return false
										},
										OnChange: func(done bool) { setDone(it.id, done) },
										Text:     it.text,
										TestID:   fmt.Sprintf("todo-%d", it.id),
										Style:    core.Style{FlexGrow: 1, FlexShrink: core.Shrink(1)},
									},
									ui.IconButton{Icon: lucide.Trash, Label: "Delete", Variant: ui.IconButtonGhost,
										TestID: fmt.Sprintf("delete-%d", it.id), OnPress: func() { remove(it.id) }},
								}}
						},
					},
				},
			}},
	}, ui.NavHeader{
		OnBack:   func() { nav.Pop(1) },
		Trailing: []core.Node{switchThemeButton(cx)},
	})
}
