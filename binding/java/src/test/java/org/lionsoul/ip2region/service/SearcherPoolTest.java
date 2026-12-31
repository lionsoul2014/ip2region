package org.lionsoul.ip2region.service;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

import org.junit.Test;
import org.lionsoul.ip2region.xdb.Log;
import org.lionsoul.ip2region.xdb.Searcher;

public class SearcherPoolTest {

    private static final Log log = Log.getLogger(SearcherPoolTest.class).setLevel(Log.DEBUG);

    @Test
    public void testV4SearcherPool() throws Exception {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(5)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();


        final String ipStr = "58.250.36.41";
        final SearcherPool v4Pool = SearcherPool.create(v4Config);
        for (int i = 0; i < 20; i++) {
            final Searcher searcher = v4Pool.borrowSearcher();
            log.debugf("borrowed searcher %d: %s", i, searcher.toString());
            final String region = searcher.search(ipStr);
            log.debugf("search(%s)=%s", ipStr, region);
            v4Pool.returnSearcher(searcher);
            log.debugf("return searcher %d", i);
        }

        v4Pool.close();
        log.debugf("v4 searcher pool closed gracefully");
    }

    @Test
    public void testInMemV4SearcherPool() throws Exception {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.FullCache)
            .setSearchers(5)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();


        final String ipStr = "58.250.36.41";
        final SearcherPool v4Pool = SearcherPool.create(v4Config);
        for (int i = 0; i < 20; i++) {
            final Searcher searcher = v4Pool.borrowSearcher();
            log.debugf("borrowed searcher %d: %s", i, searcher.toString());
            final String region = searcher.search(ipStr);
            log.debugf("search(%s)=%s", ipStr, region);
            v4Pool.returnSearcher(searcher);
            log.debugf("return searcher %d", i);
        }

        v4Pool.close();
        log.debugf("v4 searcher pool closed gracefully");
    }

    @Test
    public void testV6SearcherPool() throws Exception {
        final Config v6Config = Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(5)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v6.xdb"))
            .asV6();


        final String ipStr = "240e:3b7:3272:d8d0:db09:c067:8d59:539e";
        final SearcherPool v4Pool = SearcherPool.create(v6Config);
        for (int i = 0; i < 20; i++) {
            final Searcher searcher = v4Pool.borrowSearcher();
            log.debugf("borrowed searcher %d: %s", i, searcher.toString());
            final String region = searcher.search(ipStr);
            log.debugf("search(%s)=%s", ipStr, region);
            v4Pool.returnSearcher(searcher);
            log.debugf("return searcher %d", i);
        }

        v4Pool.close();
        log.debugf("v6 searcher pool closed gracefully");
    }

    private static SearcherPool createV4Pool(int searchers) throws Exception {
        return SearcherPool.create(Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(searchers)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4());
    }

    private static CompletableFuture<Void> closeAsync(final SearcherPool pool, final long timeoutMillis) {
        return CompletableFuture.runAsync(() -> {
            try {
                pool.close(timeoutMillis);
            } catch (InterruptedException e) {
                throw new IllegalStateException(e);
            }
        });
    }

    @Test(timeout = 30000)
    public void testCloseWaitsForBorrowedSearchers() throws Exception {
        final String ipStr = "58.250.36.41";
        final SearcherPool pool = createV4Pool(2);
        final Searcher idle = pool.borrowSearcher();
        final Searcher borrowed = pool.borrowSearcher();
        pool.returnSearcher(idle);

        // the borrowed searcher keeps working while two callers close the pool
        final CompletableFuture<Void> closing = CompletableFuture.allOf(closeAsync(pool, 20000), closeAsync(pool, 20000));
        assertThrows(TimeoutException.class, () -> closing.get(300, TimeUnit.MILLISECONDS));
        assertTrue(borrowed.search(ipStr).length() > 0);

        pool.returnSearcher(borrowed);
        closing.get(10, TimeUnit.SECONDS);
        assertEquals(0, pool.getLoanCount());
        assertThrows(IOException.class, () -> idle.search(ipStr));
        assertThrows(IOException.class, () -> borrowed.search(ipStr));
    }

    @Test(timeout = 30000)
    public void testCloseTimeout() throws Exception {
        final String ipStr = "58.250.36.41";
        final SearcherPool pool = createV4Pool(2);
        final Searcher idle = pool.borrowSearcher();
        final Searcher borrowed = pool.borrowSearcher();
        pool.returnSearcher(idle);

        closeAsync(pool, 100).get(10, TimeUnit.SECONDS);
        assertThrows(IOException.class, () -> idle.search(ipStr));
        assertTrue(borrowed.search(ipStr).length() > 0);

        // returned after the timeout: closed instead of being pooled again
        pool.returnSearcher(borrowed);
        assertEquals(0, pool.getLoanCount());
        assertThrows(IOException.class, () -> borrowed.search(ipStr));
    }

    @Test(timeout = 30000)
    public void testBorrowAfterClose() throws Exception {
        final SearcherPool pool = createV4Pool(1);
        pool.close();
        assertThrows(IllegalStateException.class, pool::borrowSearcher);
    }

    @Test(timeout = 30000)
    public void testCloseWakesWaitingBorrower() throws Exception {
        final SearcherPool pool = createV4Pool(1);
        final Searcher borrowed = pool.borrowSearcher();
        final CompletableFuture<Searcher> waiting = CompletableFuture.supplyAsync(() -> {
            try {
                return pool.borrowSearcher();
            } catch (InterruptedException e) {
                throw new RuntimeException(e);
            }
        });
        assertThrows(TimeoutException.class, () -> waiting.get(300, TimeUnit.MILLISECONDS));

        closeAsync(pool, 100).get(10, TimeUnit.SECONDS);
        final ExecutionException e = assertThrows(ExecutionException.class, () -> waiting.get(10, TimeUnit.SECONDS));
        assertTrue(e.getCause() instanceof IllegalStateException);
        pool.returnSearcher(borrowed);
    }
}
