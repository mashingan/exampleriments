package main

import (
	"flag"
	"io"
	"log"
	"net/http"
	"os"
	"strings"
)

func main() {
	log.SetFlags(log.LstdFlags | log.Lshortfile)
	var url string
	flag.StringVar(&url, "url", "", "must be provided")
	flag.Parse()
	if url == "" && len(flag.Args()) > 0 {
		url = flag.Arg(0)
	}

	resp, err := http.Get(url)
	if err != nil {
		log.Println(err)
		return
	}
	fname := "downloaded_not_file"
	if cth := resp.Header.Get("content-type"); strings.HasPrefix(cth, "text/html") {
		fname += ".html"
	} else if disp := resp.Header.Get("content-disposition"); disp != "" {
		dd := strings.Split(disp, "filename=")
		if len(dd) > 0 {
			fname = strings.Trim(dd[0], "\"")
		}
	}
	defer resp.Body.Close()
	f, err := os.Create(fname)
	if err != nil {
		log.Fatal(err)
	}
	io.Copy(f, resp.Body)
}
