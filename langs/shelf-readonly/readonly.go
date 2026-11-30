// A read-only window in Go: ServeMux with the method in the pattern
// ("GET /works/{key}", Go 1.22 and later). A method with no pattern gets
// 405 and an Allow header, from the mux itself. The JSON leaves out a
// field marked json:"-".
// Go で読むだけの窓口：パターンにメソッドを書く ServeMux（"GET /works/{key}"。
// Go 1.22 から）。パターンのないメソッドには、mux 自身が 405 と Allow の
// ヘッダーを返す。json:"-" の印を付けたフィールドは、JSON に出ない
package main

import (
	"encoding/json"
	"fmt"
	"net/http"
	"net/http/httptest"
	"strings"
)

// ANCHOR: work
type Work struct {
	Key      string `json:"key"`
	Title    string `json:"title"`
	Rating   int    `json:"rating"`
	BoughtAt string `json:"-"` // never goes out / 外に出さない
}

// ANCHOR_END: work

// ANCHOR: mux
// Go (only GET patterns: the mux says 405 to the rest)
// Go（GET のパターンだけ：ほかには mux が 405 と言う）
func routes(works map[string]Work) *http.ServeMux {
	mux := http.NewServeMux()
	mux.HandleFunc("GET /works/{key}", func(w http.ResponseWriter, r *http.Request) {
		work, ok := works[r.PathValue("key")]
		if !ok {
			http.NotFound(w, r)
			return
		}
		w.Header().Set("Content-Type", "application/json")
		json.NewEncoder(w).Encode(work)
	})
	return mux
}

// ANCHOR_END: mux

func ask(mux *http.ServeMux, method, path string) *httptest.ResponseRecorder {
	answer := httptest.NewRecorder()
	mux.ServeHTTP(answer, httptest.NewRequest(method, path, nil))
	return answer
}

func main() {
	mux := routes(map[string]Work{
		"4763516aeee00bb9": {"4763516aeee00bb9", "はじめてのドラゴン学", 90, "古本市"},
	})
	shown := ask(mux, "GET", "/works/4763516aeee00bb9")
	if shown.Code != 200 || strings.Contains(shown.Body.String(), "古本市") {
		panic(shown.Body.String())
	}
	for _, method := range []string{"POST", "PUT", "PATCH", "DELETE"} {
		answer := ask(mux, method, "/works/4763516aeee00bb9")
		if answer.Code != 405 || answer.Header().Get("Allow") != "GET, HEAD" {
			panic(fmt.Sprint(method, answer.Code, answer.Header()))
		}
	}
	fmt.Println("go: only GET, 405 for the rest")
}
