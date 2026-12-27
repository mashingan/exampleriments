package main

import (
	"fmt"
	"strings"
	"time"

	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/icons/lucide"
	"github.com/nsgo-dev/nsgo/ui"
)

func todoList(cx *core.Scope) core.Node {
	type itemRow struct {
		id     int
		action string
		isDone bool
	}
	items := make([]itemRow, 0, 12)
	for i := range 12 {
		items = append(items, itemRow{i, fmt.Sprintf("task-%02d", i), false})
	}
	nextid := core.NewSignal(cx, len(items))
	// nextid := core.NewSignal(cx, 0)
	listItem := core.NewSignalFunc(cx, items, nil)
	colors := ui.ColorsOf(cx)
	addTaskText := core.NewSignal(cx, "")
	listAdd := func() {
		task := strings.TrimSpace(addTaskText.Get())
		if task == "" {
			return
		}
		id := nextid.Get()
		nextid.Set(id + 1)
		listItem.Update(func(ir []itemRow) []itemRow {
			return append(ir, itemRow{id, task, false})
		})
		addTaskText.Set("")
	}
	setDone := func(id int, done bool) {
		listItem.Update(func(ir []itemRow) []itemRow {
			next := append([]itemRow(nil), ir...)
			for i := range next {
				if next[i].id == id {
					next[i].isDone = done
				}
			}
			return next
		})
	}
	listRemove := func(id int) {
		listItem.Update(func(ir []itemRow) []itemRow {
			out := ir[:0:0]
			for _, it := range ir {
				if it.id != id {
					out = append(out, it)
				}
			}
			return out
		})
	}
	redc := core.RGB(0xff0000)
	yellowc := core.RGB(0xffff00)
	greenc := core.RGB(0x00ff00)
	return core.List{
		Style: core.Style{
			FlexGrow:    1,
			Borders:     core.All(2),
			CornerRadii: core.AllCorners(10),
			BorderColors: core.EdgeColors{
				Top:    greenc,
				Right:  greenc.Faded(0.5),
				Bottom: greenc.Faded(0.2),
				Left:   greenc.Faded(0.7),
			},
			MinHeight: core.Pct(20),
			Gradients: []core.Gradient{
				{
					Kind:     core.GradientLinear,
					Angle:    90,
					ToCorner: core.ToBottomRight,
					Circle:   false,
					Extent:   core.ExtentFarthestSide,
					Center:   core.ObjectPosition{},
					Stops: []core.ColorStop{
						{Color: redc, At: core.Pct(25)},
						{Color: redc.Faded(0.314), At: core.Pct(50)},
						{Color: redc.Faded(0.633), At: core.Pct(75)},
						{Color: yellowc, At: core.Pct(100)},
					},
					Repeating: false,
					Space:     0,
				},
				core.LinearGradient(275, redc, redc.Faded(0.314), redc.Faded(0.633), yellowc),
			},
			Transition: core.Transition{
				Duration: 300 * time.Millisecond,
				Delay:    50 * time.Millisecond,
				Easing:   core.EaseIn,
				// Properties: core.TransitionBorder,
			},
		},
		Count: func() int {
			return len(listItem.Get())
		},
		Key: func(i int) any {
			return listItem.Get()[i].id
		},
		Row: func(cx *core.Scope, row core.ListRow) core.Node {
			index := row.Index()
			item := listItem.Get()[index]
			return core.View{
				Style: core.Style{Direction: core.Row, Margin: core.Symmetric(0, 5)},
				Children: []core.Node{
					ui.Checkbox{
						Checked: func() bool {
							for _, x := range listItem.Get() {
								if x.id == index {
									return x.isDone
								}
							}
							return false
						},
						OnChange: func(checked bool) {
							setDone(item.id, checked)
						},
						Text:  item.action,
						Style: core.Style{FlexGrow: 1, FlexShrink: core.Shrink(1)},
					},
					ui.IconButton{
						Icon: lucide.Trash,
						// Label: "Button Trash to remove task",
						Variant: ui.IconButtonGhost,
						OnPress: func() {
							listRemove(item.id)
						},
						// TestID: fmt.Sprintf("todo-checkbox-button-x-%d", index),
					},
				},
			}
		},
		EstimatedSize: 44,
		Gap:           0,
		Header: core.View{
			Style: core.Style{Margin: core.All(5)},
			Children: []core.Node{
				ui.Textf(func() string {
					li := listItem.Get()
					done := 0
					for _, it := range li {
						if it.isDone {
							done++
						}
					}
					return fmt.Sprintf("Our current task is %d, with done %d",
						len(li), done)
				}, 12, ui.Regular, colors.Faint),
				core.View{
					Style: core.Style{Direction: core.Row},
					Children: []core.Node{
						ui.Input{
							Style:       core.Style{FlexGrow: 1, Width: core.Pct(70)},
							Value:       addTaskText.Get,
							OnChange:    addTaskText.Set,
							Placeholder: "Add more task!",
							OnSubmit: func(text string) {
								if text == "" {
									return
								}
								listAdd()
							},
						},
						ui.Spacer{},
						ui.Button{Text: "Add Task", Icon: lucide.Plus, OnPress: listAdd},
					},
				},
			},
		},
		Footer: nil,
		Empty: core.View{
			Style: core.Style{
				JustifyContent: core.JustifyCenter,
			},
			Children: []core.Node{
				ui.Text("Empty task, add more task", 24, ui.Bold, colors.Text),
			},
		},
	}
}
