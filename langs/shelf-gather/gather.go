// Asking every member at once, in Go: a goroutine for each, a context
// with a time limit, and a WaitGroup to wait for all. Each goroutine
// writes only its own slot, so no lock is needed.
// メンバー全員に一度に聞く（Go）：1人に1つの goroutine、時間を区切った
// context、全員を待つ WaitGroup。goroutine は自分の枠にだけ書くので、
// 錠は要らない
package main

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"
)

// A shelf that answers after a while, or fails.
// しばらくして答えるか、失敗する本棚
func shelf(ctx context.Context, wait time.Duration, broken bool) ([]string, error) {
	select {
	case <-time.After(wait):
		if broken {
			return nil, errors.New("つながりません")
		}
		return []string{"本"}, nil
	case <-ctx.Done():
		return nil, ctx.Err()
	}
}

type Member struct {
	Name   string
	Wait   time.Duration
	Broken bool
}

// ANCHOR: reply
type Reply struct {
	Works []string
	Err   error // nil: arrived / nil なら届いた
}

// ANCHOR_END: reply

// ANCHOR: askAll
// Go (a goroutine each, all at once)
// Go（1人に1つの goroutine で、全員に一度に）
func askAll(members []Member, limit time.Duration) []Reply {
	replies := make([]Reply, len(members))
	var wg sync.WaitGroup
	for i, m := range members {
		wg.Add(1)
		go func() {
			defer wg.Done()
			ctx, cancel := context.WithTimeout(context.Background(), limit)
			defer cancel()
			works, err := shelf(ctx, m.Wait, m.Broken)
			replies[i] = Reply{works, err}
		}()
	}
	wg.Wait()
	return replies
}

// ANCHOR_END: askAll

func main() {
	members := []Member{
		{"ラムダくん", 0, false},
		{"遅い人1", time.Second, false},
		{"遅い人2", time.Second, false},
		{"Rust くん", 0, true},
	}
	start := time.Now()
	replies := askAll(members, 300*time.Millisecond)
	took := time.Since(start)
	if replies[0].Err != nil ||
		!errors.Is(replies[1].Err, context.DeadlineExceeded) ||
		!errors.Is(replies[2].Err, context.DeadlineExceeded) ||
		replies[3].Err == nil || took > 500*time.Millisecond {
		panic(fmt.Sprint(replies, took))
	}
	fmt.Println("go: all at once, in", took.Round(100*time.Millisecond))
}
