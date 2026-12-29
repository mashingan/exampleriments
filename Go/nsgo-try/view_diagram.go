package main

import (
	"fmt"
	"time"

	"github.com/nsgo-dev/nsgo-rich/diagram"
	"github.com/nsgo-dev/nsgo-rich/formula"
	"github.com/nsgo-dev/nsgo/base"
	"github.com/nsgo-dev/nsgo/base/textview"
	"github.com/nsgo-dev/nsgo/core"
	"github.com/nsgo-dev/nsgo/ui"
)

func loadDiagram(cx *core.Scope, nav *base.Nav[string]) base.NavPage {
	const docs = `
# Notes

Energy and mass are related by $E = mc^2$.

$$
x = \frac{-b \pm \sqrt{b^2 - 4ac}}{2a}
$$

`
	const mermaid = `
gantt
	title Website Redesign Project
	dateFormat YYYY-MM-DD
	%%%%axisFormat %%d/%%m
	tickInterval 1hour
	excludes weekends

	section Discovery
		Stakeholder interviews :done, interviews, %s, 5d
		Competitive analysis   :done, analysis, %s, 4d

	section Design
		Wireframes             :active, wireframes, after interviews, 7d
		Visual design          :design, after wireframes, 10d
		Design sign-off        :milestone, after design, 0d

	section Development
		Frontend build         :crit, frontend, after design, 15d
		CMS integration        :cms, after wireframes, 12d
		Content migration      :content, after cms, 5d

	section Launch
		QA testing             :qa, after frontend content, 5d
		Go live                :milestone, after qa, 0d
`
	const (
		yyyymmdd = "2006-01-02"
		diffday  = -30
		day      = 24 * time.Hour
		nextdiff = 2
	)
	now := time.Now()
	start := now.Add(diffday * day)
	mmd := fmt.Sprintf(mermaid, start.Format(yyyymmdd), start.Add(nextdiff*day).Format(yyyymmdd))
	// 		"```mermaid" + `
	// gantt
	//     dateFormat  YYYY-MM-DD
	//     title       Adding GANTT diagram functionality to mermaid
	//     excludes    weekends
	//     %% (` + "`excludes`" + ` accepts specific dates in YYYY-MM-DD format, days of the week ("sunday") or "weekends", but not the word "weekdays".)

	//     section A section
	//     Completed task            :done,    des1, 2014-01-06,2014-01-08
	//     Active task               :active,  des2, 2014-01-09, 3d
	//     Future task               :         des3, after des2, 5d
	//     Future task2              :         des4, after des3, 5d

	//     section Critical tasks
	//     Completed task in the critical line :crit, done, 2014-01-06,24h
	//     Implement parser and jison          :crit, done, after des1, 2d
	//     Create tests for parser             :crit, active, 3d
	//     Future task in critical line        :crit, 5d
	//     Create tests for renderer           :2d
	//     Add to mermaid                      :until isadded
	//     Functionality added                 :milestone, isadded, 2014-01-25, 0d

	//     section Documentation
	//     Describe gantt syntax               :active, a1, after des1, 3d
	//     Add gantt diagram to demo page      :after a1  , 20h
	//     Add another diagram to demo page    :doc1, after a1  , 48h

	//     section Last section
	//     Describe gantt syntax               :after doc1, 3d
	//     Add gantt diagram to demo page      :20h
	//     Add another diagram to demo page    :48h
	// ` + "```\n"
	return ui.NavPage(cx, base.NavPage{
		Title: "View Diagram",
		Children: []core.Node{
			core.View{
				Style: core.Style{
					FlexGrow:   1,
					PaddingEnv: core.EnvAll(core.EnvSafeArea),
				},
				Children: []core.Node{
					core.Scroll{
						Style: core.Style{
							FlexShrink: core.Shrink(1),
							Padding:    core.Symmetric(0, 10),
						},
						Children: []core.Node{
							core.View{
								Style: core.Style{
									AlignItems: core.AlignStart,
									Direction:  core.Column,
								},
								Children: []core.Node{
									ui.TextView{
										Markdown: docs, Selectable: true,
										Plugins: []textview.Plugin{formula.Plugin()},
									},
									diagram.View{Source: mmd},
								},
							},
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
