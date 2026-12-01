package org.lionsoul.ip2region.service;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.io.BufferedReader;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import org.junit.Test;
import org.lionsoul.ip2region.xdb.InetAddressException;
import org.lionsoul.ip2region.xdb.Log;
import org.lionsoul.ip2region.xdb.Util;
import org.lionsoul.ip2region.xdb.XdbException;

public class Ip2RegionTest {

    private static final Log log = Log.getLogger(Ip2RegionTest.class).setLevel(Log.DEBUG);

    @Test
    public void TestConfigCreate() throws IOException, XdbException, InetAddressException, InterruptedException, InvalidConfigException {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.NoCache)
            .setSearchers(10)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();

        final Config v6Config = Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(10)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v6.xdb"))
            .asV6();

        byte[] v4Bytes = Util.parseIP("113.92.157.29");
        byte[] v6Bytes = Util.parseIP("240e:3b7:3272:d8d0:db09:c067:8d59:539e");
        final Ip2Region ip2Region = Ip2Region.create(v4Config, v6Config);
        for (int i = 0; i < 50; i++) {
            v4Bytes = Util.ipAddOne(v4Bytes);
            v6Bytes = Util.ipAddOne(v6Bytes);
            final String v4Region = ip2Region.search(v4Bytes);
            final String v6Region = ip2Region.search(v6Bytes);
            log.debugf("search(%s)=%s, search(%s)=%s", Util.ipToString(v4Bytes), v4Region, Util.ipToString(v6Bytes), v6Region);
        }

        ip2Region.close();
        log.debugf("ip2region closed gracefully");
    }

    @Test
    public void TestPathCreate() throws InetAddressException, IOException, XdbException, InterruptedException, InvalidConfigException {
        byte[] v4Bytes = Util.parseIP("113.92.157.29");
        byte[] v6Bytes = Util.parseIP("240e:3b7:3272:d8d0:db09:c067:8d59:539e");
        final Ip2Region ip2Region = Ip2Region.create(ConfigTest.getDataPath("ip2region_v4.xdb"), ConfigTest.getDataPath("ip2region_v6.xdb"));
        for (int i = 0; i < 50; i++) {
            v4Bytes = Util.ipAddOne(v4Bytes);
            v6Bytes = Util.ipAddOne(v6Bytes);
            final String v4Region = ip2Region.search(v4Bytes);
            final String v6Region = ip2Region.search(v6Bytes);
            log.debugf("search(%s)=%s, search(%s)=%s", Util.ipToString(v4Bytes), v4Region, Util.ipToString(v6Bytes), v6Region);
        }

        ip2Region.close();
        log.debugf("ip2region closed gracefully");
    }

    @Test
    public void TestInMemSearch() throws IOException, XdbException, InetAddressException, InterruptedException, InvalidConfigException {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.BufferCache)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();

        final Config v6Config = Config.custom()
            .setCachePolicy(Config.BufferCache)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v6.xdb"))
            .asV6();

        byte[] v4Bytes = Util.parseIP("113.92.157.29");
        byte[] v6Bytes = Util.parseIP("240e:3b7:3272:d8d0:db09:c067:8d59:539e");
        final Ip2Region ip2Region = Ip2Region.create(v4Config, v6Config);
        for (int i = 0; i < 50; i++) {
            v4Bytes = Util.ipAddOne(v4Bytes);
            v6Bytes = Util.ipAddOne(v6Bytes);
            final String v4Region = ip2Region.search(v4Bytes);
            final String v6Region = ip2Region.search(v6Bytes);
            log.debugf("search(%s)=%s, search(%s)=%s", Util.ipToString(v4Bytes), v4Region, Util.ipToString(v6Bytes), v6Region);
        }

        ip2Region.close();
        log.debugf("ip2region closed gracefully");
    }

    @Test
    public void TestConcurrentCall() throws IOException, XdbException, InetAddressException, InterruptedException, InvalidConfigException, ExecutionException {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(15)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();

        final Config v6Config = Config.custom()
            .setCachePolicy(Config.VIndexCache)
            .setSearchers(15)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v6.xdb"))
            .asV6();

        byte[] v4Bytes = Util.parseIP("1.2.3.4");
        byte[] v6Bytes = Util.parseIP("240e:3b7:3272:d8d0:db09:c067:8d59:539e");
        final String v4Region = sourceRegion("ipv4_source.txt", v4Bytes);
        final String v6Region = sourceRegion("ipv6_source.txt", v6Bytes);
        // Different regions let the searches below tell the address families apart.
        assertTrue(
            String.format("source regions = \"%s\" (IPv4), \"%s\" (IPv6), want two different non-empty regions", v4Region, v6Region),
            !v4Region.isEmpty() && !v6Region.isEmpty() && !v4Region.equals(v6Region));
        final String v4Search = "search(" + Util.ipToString(v4Bytes) + ")";
        final String v6Search = "search(" + Util.ipToString(v6Bytes) + ")";

        final int threads = 100;
        final Ip2Region ip2Region = Ip2Region.create(v4Config, v6Config);
        final ExecutorService pool = Executors.newFixedThreadPool(threads);
        try {
            final Callable<Void> worker = () -> {
                for (int j = 0; j < 2500; j++) {
                    assertEquals(v4Search, v4Region, ip2Region.search(v4Bytes));
                    assertEquals(v6Search, v6Region, ip2Region.search(v6Bytes));
                }
                return null;
            };
            for (final Future<Void> result : pool.invokeAll(Collections.nCopies(threads, worker))) {
                result.get();
            }
        } finally {
            pool.shutdownNow();
            try {
                // Close the searchers only after every worker has stopped.
                assertTrue("search workers still running after one minute", pool.awaitTermination(1, TimeUnit.MINUTES));
            } finally {
                ip2Region.close();
            }
        }
    }

    @Test
    public void TestV4Only() throws IOException, XdbException, InetAddressException, InterruptedException, InvalidConfigException {
        final Config v4Config = Config.custom()
            .setCachePolicy(Config.NoCache)
            .setXdbPath(ConfigTest.getDataPath("ip2region_v4.xdb"))
            .asV4();

        byte[] v4Bytes = Util.parseIP("113.92.157.29");
        byte[] v6Bytes = Util.parseIP("240e:3b7:3272:d8d0:db09:c067:8d59:539e");
        final Ip2Region ip2Region = Ip2Region.create(v4Config, null);
        for (int i = 0; i < 10; i++) {
            v4Bytes = Util.ipAddOne(v4Bytes);
            final String v4Region = ip2Region.search(v4Bytes);
            final String v6Region = ip2Region.search(v6Bytes);
            log.debugf("search(%s)=%s, search(%s)=%s", Util.ipToString(v4Bytes), v4Region, Util.ipToString(v6Bytes), v6Region);
        }

        ip2Region.close();
        log.debugf("ip2region closed gracefully");
    }

    // Returns the region of the range in the source file that covers ip.
    private static String sourceRegion(String srcFile, byte[] ip) throws IOException, InetAddressException {
        final String srcPath = ConfigTest.getDataPath(srcFile);
        // java.io takes the code source path on Windows, which java.nio.file rejects.
        try (BufferedReader reader = new BufferedReader(new InputStreamReader(new FileInputStream(srcPath), StandardCharsets.UTF_8))) {
            String line;
            while ((line = reader.readLine()) != null) {
                line = line.trim();
                if (line.isEmpty() || line.startsWith("#")) {
                    continue;
                }

                final String[] ps = line.split("\\|", 3);
                if (ps.length != 3) {
                    throw new AssertionError("invalid segment " + line + " in " + srcPath);
                }

                final byte[] sip = Util.parseIP(ps[0]);
                final byte[] eip = Util.parseIP(ps[1]);
                if (sip.length == ip.length && Util.ipCompare(sip, ip) <= 0 && Util.ipCompare(ip, eip) <= 0) {
                    return ps[2];
                }
            }
        }

        throw new AssertionError(Util.ipToString(ip) + " is not covered by " + srcPath);
    }

}
