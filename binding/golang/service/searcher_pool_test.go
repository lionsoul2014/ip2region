// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.

package service

import (
	"fmt"
	"io"
	"os"
	"path/filepath"
	"sync"
	"testing"
	"time"
)

func TestV4SearcherPool(t *testing.T) {
	v4Config, err := NewV4Config(VIndexCache, "../../../data/ip2region_v4.xdb", 5)
	if err != nil {
		t.Fatalf("failed to new v4 config: %s", err)
	}

	searcherPool, err := NewSearcherPool(v4Config)
	if err != nil {
		t.Fatalf("failed to create searcher pool: %s", err)
	}

	ipString := "219.133.110.197"
	for i := 0; i < 20; i++ {
		searcher := searcherPool.BorrowSearcher()
		region, err := searcher.Search(ipString)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", ipString, err)
		}

		fmt.Printf("%2d->search(%s)=%s\n", i, ipString, region)
		searcherPool.ReturnSearcher(searcher)
	}

	// borrow one at last for Close timeout wait testing ONLY
	// searcherPool.BorrowSearcher()

	// close the searcher pool
	searcherPool.Close()
}

func TestV6SearcherPool(t *testing.T) {
	v6Config, err := NewV6Config(VIndexCache, "../../../data/ip2region_v6.xdb", 5)
	if err != nil {
		t.Fatalf("failed to new v6 config: %s", err)
	}

	searcherPool, err := NewSearcherPool(v6Config)
	if err != nil {
		t.Fatalf("failed to create searcher pool: %s", err)
	}

	ipString := "240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6"
	for i := 0; i < 20; i++ {
		searcher := searcherPool.BorrowSearcher()
		region, err := searcher.Search(ipString)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", ipString, err)
		}

		fmt.Printf("%2d->search(%s)=%s\n", i, ipString, region)
		searcherPool.ReturnSearcher(searcher)
	}

	// borrow one at last for Close timeout wait testing ONLY
	// searcherPool.BorrowSearcher()

	// close the searcher pool
	searcherPool.Close()
}

func TestBorrowAfterClose(t *testing.T) {
	v4Config, err := NewV4Config(VIndexCache, "../../../data/ip2region_v4.xdb", 2)
	if err != nil {
		t.Fatalf("failed to new v4 config: %s", err)
	}

	searcherPool, err := NewSearcherPool(v4Config)
	if err != nil {
		t.Fatalf("failed to create searcher pool: %s", err)
	}

	searcherPool.Close()

	// borrowing after close should return nil immediately instead of blocking forever
	done := make(chan struct{})
	go func() {
		defer close(done)
		if s := searcherPool.BorrowSearcher(); s != nil {
			t.Errorf("BorrowSearcher after close: %v returned, nil expected", s)
		}
	}()

	select {
	case <-done:
	case <-time.After(3 * time.Second):
		t.Fatal("BorrowSearcher after close blocked forever")
	}
}

func _copyFile(src, dst string) error {
	srcFile, err := os.Open(src)
	if err != nil {
		return err
	}
	defer srcFile.Close()

	dstFile, err := os.Create(dst)
	if err != nil {
		return err
	}
	defer dstFile.Close()

	_, err = io.Copy(dstFile, srcFile)
	return err
}

func TestSearcherPoolErrorClose(t *testing.T) {
	// copy the xdb to a temp file
	var tmpFile = filepath.Join(t.TempDir(), "ip2region_v4.xdb")
	err := _copyFile("../../../data/ip2region_v4.xdb", tmpFile)
	if err != nil {
		t.Fatalf("copy ip2region_v4.xdb: %s", err)
	}

	v4Config, err := NewV4Config(VIndexCache, tmpFile, 5)
	if err != nil {
		t.Fatalf("failed to new v4 config: %s", err)
	}

	// remove the tmp file
	if err = os.Remove(tmpFile); err != nil {
		t.Logf("failed to remove tmp file %s: %s", tmpFile, err)
	}

	_, err = NewSearcherPool(v4Config)
	t.Logf("searcher pool create: %s", err)
}

func newTestV4Pool(t *testing.T, searchers int) *SearcherPool {
	t.Helper()
	v4Config, err := NewV4Config(VIndexCache, "../../../data/ip2region_v4.xdb", searchers)
	if err != nil {
		t.Fatalf("failed to new v4 config: %s", err)
	}
	pool, err := NewSearcherPool(v4Config)
	if err != nil {
		t.Fatalf("failed to create searcher pool: %s", err)
	}
	return pool
}

func TestCloseIdempotentAndConcurrent(t *testing.T) {
	pool := newTestV4Pool(t, 2)
	s := pool.BorrowSearcher()
	if s == nil {
		t.Fatal("expected borrowed searcher, got nil")
	}

	var wg sync.WaitGroup
	for i := 0; i < 2; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			pool.CloseTimeout(3 * time.Second)
		}()
	}

	time.Sleep(50 * time.Millisecond)
	pool.ReturnSearcher(s)

	done := make(chan struct{})
	go func() {
		defer close(done)
		wg.Wait()
	}()

	select {
	case <-done:
	case <-time.After(time.Second):
		t.Fatal("concurrent CloseTimeout did not return promptly after return")
	}

	// Closing an already closed pool again must not panic.
	pool.Close()
	if got := pool.LoanCount(); got != 0 {
		t.Fatalf("LoanCount after close = %d, want 0", got)
	}
}

func TestCloseReturnsPromptlyWhenBorrowedSearcherReturns(t *testing.T) {
	pool := newTestV4Pool(t, 2)
	s := pool.BorrowSearcher()
	if s == nil {
		t.Fatal("expected borrowed searcher, got nil")
	}

	start := time.Now()
	closed := make(chan struct{})
	go func() {
		defer close(closed)
		pool.CloseTimeout(5 * time.Second)
	}()

	time.Sleep(50 * time.Millisecond)
	pool.ReturnSearcher(s)

	select {
	case <-closed:
	case <-time.After(time.Second):
		t.Fatal("CloseTimeout waited past return instead of waking up promptly")
	}

	if elapsed := time.Since(start); elapsed >= time.Second {
		t.Fatalf("CloseTimeout took %v, expected prompt return after searcher was returned", elapsed)
	}
	if got := pool.LoanCount(); got != 0 {
		t.Fatalf("LoanCount after close = %d, want 0", got)
	}
}

func TestCloseStopsAtTimeoutAndLateReturnClosesSearcher(t *testing.T) {
	pool := newTestV4Pool(t, 2)
	s := pool.BorrowSearcher()
	if s == nil {
		t.Fatal("expected borrowed searcher, got nil")
	}

	start := time.Now()
	pool.CloseTimeout(80 * time.Millisecond)
	if elapsed := time.Since(start); elapsed > time.Second {
		t.Fatalf("CloseTimeout took %v, expected return near 80ms timeout", elapsed)
	}
	if got := pool.LoanCount(); got != 1 {
		t.Fatalf("LoanCount at timeout = %d, want 1", got)
	}

	// Returning after timeout must close the searcher and drop LoanCount to 0.
	pool.ReturnSearcher(s)
	if got := pool.LoanCount(); got != 0 {
		t.Fatalf("LoanCount after late return = %d, want 0", got)
	}
	pool.CloseTimeout(time.Second)
}

func TestCloseWakesWaitingBorrower(t *testing.T) {
	pool := newTestV4Pool(t, 1)
	held := pool.BorrowSearcher()
	if held == nil {
		t.Fatal("expected borrowed searcher, got nil")
	}

	borrowDone := make(chan struct{})
	go func() {
		defer close(borrowDone)
		if s := pool.BorrowSearcher(); s != nil {
			t.Errorf("waiting BorrowSearcher returned %v after close, want nil", s)
			pool.ReturnSearcher(s)
		}
	}()

	time.Sleep(30 * time.Millisecond)
	closeDone := make(chan struct{})
	go func() {
		defer close(closeDone)
		pool.CloseTimeout(3 * time.Second)
	}()

	select {
	case <-borrowDone:
	case <-time.After(time.Second):
		t.Fatal("waiting BorrowSearcher was not woken by CloseTimeout")
	}

	pool.ReturnSearcher(held)
	select {
	case <-closeDone:
	case <-time.After(time.Second):
		t.Fatal("CloseTimeout did not finish after held searcher was returned")
	}
	if got := pool.LoanCount(); got != 0 {
		t.Fatalf("LoanCount after close = %d, want 0", got)
	}
}

func TestConcurrentBorrowReturnAndClose(t *testing.T) {
	pool := newTestV4Pool(t, 4)
	var wg sync.WaitGroup
	for i := 0; i < 16; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			for j := 0; j < 200; j++ {
				s := pool.BorrowSearcher()
				if s == nil {
					return
				}
				if _, err := s.Search("219.133.110.197"); err != nil {
					t.Errorf("search failed: %v", err)
				}
				pool.ReturnSearcher(s)
			}
		}()
	}

	time.Sleep(5 * time.Millisecond)
	var closeWg sync.WaitGroup
	for i := 0; i < 2; i++ {
		closeWg.Add(1)
		go func() {
			defer closeWg.Done()
			pool.CloseTimeout(3 * time.Second)
		}()
	}

	closeWg.Wait()
	wg.Wait()
	if got := pool.LoanCount(); got != 0 {
		t.Fatalf("LoanCount after concurrent close = %d, want 0", got)
	}
}
