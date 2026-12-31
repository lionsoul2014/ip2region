// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.

package org.lionsoul.ip2region.service;

import java.io.IOException;
import java.util.LinkedList;
import java.util.Queue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.Condition;
import java.util.concurrent.locks.ReentrantLock;

import org.lionsoul.ip2region.xdb.Searcher;

/**
 * ip2region searcher pool manager to provider Concurrency search support.
 * 
 * @author Leon<chenxin619315@gmail.com>
 * Date 2025/11/21
*/
public class SearcherPool {
    // config instance
    public final Config config;

    // searcher pool
    private final Queue<Searcher> pool;

    // lock & conditions
    private final ReentrantLock lock;
    private final Condition emptyCondition;
    private final Condition fullCondition;

    // searcher numbers that was loaned out
    private int loanCount;

    // set once the close was called
    private boolean closed = false;

    // static method to create and init the searcher pool
    public static final SearcherPool create(final Config config) throws IOException {
        return new SearcherPool(config).init();
    }

    public static final SearcherPool create(final Config config, boolean fair) throws IOException {
        return new SearcherPool(config, fair).init();
    }

    protected SearcherPool(Config config) throws IOException {
        this(config, false);
    }

    protected SearcherPool(Config config, boolean fair) {
        assert config.searchers > 0;
        this.config = config;
        this.pool = new LinkedList<>();
        this.lock = new ReentrantLock(fair);
        this.emptyCondition = this.lock.newCondition();
        this.fullCondition = this.lock.newCondition();
        this.loanCount = 0;
    }

    protected SearcherPool init() throws IOException {
        // create the searchers
        for (int i = pool.size(); i < config.searchers; i++) {
            final Searcher searcher = new Searcher(config.ipVersion, config.xdbFile, config.vIndex, config.cBuffer);
            pool.add(searcher);
        }

        return this;
    }

    public int getLoanCount() {
        lock.lock();
        int lc = this.loanCount;
        lock.unlock();
        return lc;
    }

    // @throws IllegalStateException if the pool was closed
    public Searcher borrowSearcher() throws InterruptedException {
        lock.lock();
        try {
            while (!closed && pool.isEmpty()) {
                emptyCondition.await();
            }

            if (closed) {
                throw new IllegalStateException("searcher pool already closed");
            }

            loanCount++;
            return pool.poll();
        } finally {
            lock.unlock();
        }
    }

    public void returnSearcher(final Searcher searcher) {
        lock.lock();
        try {
            loanCount--;
            if (closed) {
                closeSearcher(searcher);
            } else {
                pool.add(searcher);
                emptyCondition.signal();
            }

            // check and signal the full condition.
            // pool close
            if (loanCount == 0) {
                fullCondition.signalAll();
            }
        } finally {
            lock.unlock();
        }
    }

    // close the searcher pool
    public void close() throws InterruptedException {
        close(10000);
    }

    // close the idle searchers and wait at most timeoutMillis for the borrowed ones,
    // a searcher returned later is closed by #returnSearcher.
    public void close(long timeoutMillis) throws InterruptedException {
        lock.lock();
        try {
            closed = true;
            emptyCondition.signalAll();
            while (!pool.isEmpty()) {
                closeSearcher(pool.poll());
            }

            long nanos = TimeUnit.MILLISECONDS.toNanos(timeoutMillis);
            while (loanCount > 0 && nanos > 0) {
                nanos = fullCondition.awaitNanos(nanos);
            }
        } finally {
            lock.unlock();
        }
    }

    private static void closeSearcher(final Searcher searcher) {
        try {searcher.close();} catch (IOException e) {}
    }
}
