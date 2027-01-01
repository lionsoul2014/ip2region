// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.

package service

import (
	"fmt"
	"sync"
	"time"

	"github.com/lionsoul2014/ip2region/binding/golang/xdb"
)

// ---
// ip2region searcher pool
//
// @Author Lion <chenxin619315@gmail.com>
// @Date   2025/12/03

type SearcherPool struct {
	// config
	config *Config

	// searcher pool
	pool chan *xdb.Searcher

	// closing is closed once when Close/CloseTimeout begins, waking blocked borrowers.
	closing chan struct{}

	// done is closed once closing has started and all loaned searchers have been closed.
	done chan struct{}

	// mu guards closed, doneClosed, loanCount, and pool returns while closing.
	mu         sync.Mutex
	closed     bool
	doneClosed bool
	loanCount  int
}

func NewSearcherPool(config *Config) (*SearcherPool, error) {
	if config.searchers < 1 {
		return nil, fmt.Errorf("config.searchers must > 0")
	}

	var eExit = false
	var spObj = &SearcherPool{
		config:  config,
		pool:    make(chan *xdb.Searcher, config.searchers+1),
		closing: make(chan struct{}),
		done:    make(chan struct{}),
	}

	// error closing
	defer func() {
		if eExit {
			spObj.Close()
		}
	}()

	// check and create all the searchers
	for i := 0; i < config.searchers; i++ {
		searcher, err := xdb.NewSearcher(config.ipVersion, config.xdbPath, config.vIndex, config.cBuffer)
		if err != nil {
			eExit = true // active the auto error closing
			return nil, fmt.Errorf("failed to create the %dth searcher: %w", i+1, err)
		}

		// push the search to the pool
		spObj.pool <- searcher
	}

	return spObj, nil
}

// get the loaned count
func (sp *SearcherPool) LoanCount() int {
	sp.mu.Lock()
	defer sp.mu.Unlock()
	return sp.loanCount
}

func (sp *SearcherPool) BorrowSearcher() *xdb.Searcher {
	// Fast path: do not borrow once the pool has begun closing.
	select {
	case <-sp.closing:
		return nil
	default:
	}

	select {
	case <-sp.closing:
		return nil
	case s := <-sp.pool:
		sp.mu.Lock()
		if sp.closed {
			sp.mu.Unlock()
			s.Close()
			return nil
		}
		sp.loanCount++
		sp.mu.Unlock()
		return s
	}
}

func (sp *SearcherPool) ReturnSearcher(searcher *xdb.Searcher) {
	if searcher == nil {
		return
	}

	sp.mu.Lock()
	if !sp.closed {
		sp.pool <- searcher
		sp.loanCount--
		sp.mu.Unlock()
		return
	}
	sp.mu.Unlock()

	// Pool is closing or closed: close the searcher first, then update loanCount
	// and wake CloseTimeout once all borrowed searchers have been closed.
	searcher.Close()

	sp.mu.Lock()
	sp.loanCount--
	if sp.loanCount == 0 {
		sp.closeDoneLocked()
	}
	sp.mu.Unlock()
}

func (sp *SearcherPool) closeDoneLocked() {
	if !sp.doneClosed {
		sp.doneClosed = true
		close(sp.done)
	}
}

func (sp *SearcherPool) Close() {
	sp.CloseTimeout(time.Second * 10)
}

func (sp *SearcherPool) CloseTimeout(d time.Duration) {
	sp.mu.Lock()
	if !sp.closed {
		sp.closed = true
		close(sp.closing)
		if sp.loanCount == 0 {
			sp.closeDoneLocked()
		}
	}
	sp.mu.Unlock()

	// Drain and close all idle searchers currently in the pool.
	for draining := true; draining; {
		select {
		case s := <-sp.pool:
			s.Close()
		default:
			draining = false
		}
	}

	select {
	case <-sp.done:
		return
	default:
	}

	if d <= 0 {
		return
	}

	timer := time.NewTimer(d)
	defer timer.Stop()

	select {
	case <-sp.done:
	case <-timer.C:
	}
}
