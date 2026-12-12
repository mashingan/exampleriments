package main

import (
	"log/slog"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"structs"

	"github.com/ebitengine/purego"
	"golang.org/x/sys/windows"
)

const (
	NSApplicationActivationPolicyRegular = 0
	NSWindowStyleMaskTitled              = 1 << 0
	NSWindowStyleMaskClosable            = 1 << 1
	NSWindowStyleMaskMiniaturizable      = 1 << 2
	NSWindowStyleMaskResizeable          = 1 << 3
	NSBackingStoreBuffered               = 2
)

const (
	basedllpath = "d:/installer/gnustep/x64/release/bin"
	gnustep     = "gnustep-base-1_31.dll"
	gnubase     = "gnustep-corebase-0.dll"
	objcdll     = "objc.dll"
	mingwbase   = "d:/Installer/mingw64/bin"
)

var gsguideps = []string{
	"libgcc_s_seh-1.dll",
	"libstdc++-6.dll",
	"libgif-7.dll",
	"libjpeg-8.dll",
	"libpng16-16.dll",
	"libicuuc78.dll",
	"libtiff-6.dll",
	"gnustep-gui-0.dll",
}

func main() {
	runtime.LockOSThread()
	objc := windows.NewLazyDLL(filepath.Join(basedllpath, objcdll)).Handle()
	_ = objc
	basedir, err := os.ReadDir(basedllpath)
	if err != nil {
		panic(err)
	}
	skipdll := []string{gnustep, gnubase, objcdll}
	for _, f := range basedir {
		fnamelower := strings.ToLower(f.Name())
		if !strings.HasSuffix(f.Name(), ".dll") || slices.Contains(skipdll, fnamelower) {
			continue
		}
		baseload := windows.NewLazyDLL(filepath.Join(basedllpath, f.Name()))
		if err := baseload.Load(); err != nil {
			slog.Info(f.Name())
			panic(err)
		}
	}
	gnustep := windows.NewLazyDLL(filepath.Join(basedllpath, gnustep)).Handle()
	_ = gnustep
	stepBaseLoad := windows.NewLazyDLL(filepath.Join(basedllpath, gnubase))
	if err := stepBaseLoad.Load(); err != nil {
		panic(err)
	}
	stepbase := stepBaseLoad.Handle()
	_ = stepbase
	for _, dll := range gsguideps {
		slog.Info(dll)
		b := windows.NewLazyDLL(filepath.Join(mingwbase, dll))
		if err := b.Load(); err != nil {
			slog.Error("new lazy gsgui", "error", err, "dll", b, "name", dll)
		}
	}
	type (
		Class = uintptr
		ID    = uintptr
		SEL   = uintptr
		IMP   = uintptr
	)
	var (
		objc_getClass          func(name string) Class
		sel_registerName       func(name string) SEL
		objc_msgSend           func(obj ID, cmd SEL, args ...any) ID
		NSLog                  func(format ID, args ...any)
		objc_allocateClassPair func(superClass Class, name string, extraBytes uintptr) Class
		class_addMethod        func(class Class, name SEL, imp IMP, types string) bool
		objc_registerClassPair func(class Class)
	)
	purego.RegisterLibFunc(&objc_getClass, objc, "objc_getClass")
	purego.RegisterLibFunc(&sel_registerName, objc, "sel_registerName")
	purego.RegisterLibFunc(&objc_msgSend, objc, "objc_msgSend")
	purego.RegisterLibFunc(&NSLog, gnustep, "NSLog")
	purego.RegisterLibFunc(&objc_allocateClassPair, objc, "objc_allocateClassPair")
	purego.RegisterLibFunc(&class_addMethod, objc, "class_addMethod")
	purego.RegisterLibFunc(&objc_registerClassPair, objc, "objc_registerClassPair")
	nsapp := objc_msgSend(objc_getClass("NSApplication"), sel_registerName("sharedApplication"))
	objc_msgSend(nsapp, sel_registerName("setActivationPolicy:"), NSApplicationActivationPolicyRegular)
	utf8str := sel_registerName("stringWithUTF8String:")
	nsStrCls := objc_getClass("NSString")
	wtitle := objc_msgSend(nsStrCls, utf8str, "Hello world 異世界!")
	fmts := objc_msgSend(nsStrCls, utf8str, "this is from windows: %@")
	NSLog(wtitle)
	NSLog(fmts, wtitle)

	allocSEL := sel_registerName("alloc")
	wnd := objc_msgSend(objc_getClass("NSWindow"), allocSEL)
	styleMask := NSWindowStyleMaskClosable | NSWindowStyleMaskTitled
	wnd = objc_msgSend(wnd, sel_registerName("initWithContentRect:styleMask:backing:defer:"),
		NSMakeRect(0, 0, 320, 240),
		styleMask,
		NSBackingStoreBuffered,
		false,
	)
	appDlgt := objc_allocateClassPair(objc_getClass("NSObject"), "AppDelegate", 0)
	terminateImp := func(self ID, _cmd SEL) uintptr {
		return 1
	}
	if !class_addMethod(appDlgt, sel_registerName("applicationShouldTerminateAfterLastWindowClosed:"),
		purego.NewCallback(terminateImp), "C@:@") {
		NSLog(objc_msgSend(nsStrCls, utf8str, "cannot add delegate method"))
	}
	objc_registerClassPair(appDlgt)
	delegate := objc_msgSend(appDlgt, allocSEL)
	delegate = objc_msgSend(delegate, sel_registerName("init"))
	objc_msgSend(nsapp, sel_registerName("setDelegate:"), delegate)
	objc_msgSend(wnd, sel_registerName("setTitle:"), wtitle)
	objc_msgSend(wnd, sel_registerName("makeKeyAndOrderFront:"), 0)
	objc_msgSend(wnd, sel_registerName("center"))
	hellogo := objc_msgSend(objc_getClass("NSString"), utf8str, "Hello from Go!")
	label := objc_msgSend(objc_getClass("NSTextField"), sel_registerName("labelWithString:"), hellogo)
	objc_msgSend(label, sel_registerName("setFrame:"), NSMakeRect(20, 180, 280, 24))
	contentView := objc_msgSend(wnd, sel_registerName("contentView"))
	objc_msgSend(contentView, sel_registerName("addSubview:"), label)

	objc_msgSend(nsapp, sel_registerName("activateIgnoringOtherApps:"), true)
	NSLog(objc_msgSend(nsStrCls, utf8str, "ready to run"))
	objc_msgSend(nsapp, sel_registerName("run"))
	NSLog(objc_msgSend(nsStrCls, utf8str, "why not running?"))

}

type NSPoint struct {
	_    structs.HostLayout
	X, Y float64
}

type NSSize struct {
	_             structs.HostLayout
	Width, Height float64
}

type NSRect struct {
	_      structs.HostLayout
	Origin NSPoint
	Size   NSSize
}

func NSMakeRect(x, y, width, height float64) NSRect {
	return NSRect{Origin: NSPoint{X: x, Y: y}, Size: NSSize{Width: width, Height: height}}
}
