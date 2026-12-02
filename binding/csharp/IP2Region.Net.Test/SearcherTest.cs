// Copyright 2025 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.
// @Author Alan <lzh.shap@gmail.com>
// @Date   2023/07/25
// Updated by Argo Zhang <argo@live.ca> at 2025/11/21

using IP2Region.Net.Abstractions;
using IP2Region.Net.XDB;
using Microsoft.Extensions.DependencyInjection;
using System.Net;
using Xunit;

namespace IP2Region.Net.Test;

public class SearcherTest
{
    private readonly string _xdbPathV4 = Path.Combine(AppContext.BaseDirectory, "TestData", "ip2region_v4.xdb");
    private readonly string _xdbPathV6 = Path.Combine(AppContext.BaseDirectory, "TestData", "ip2region_v6.xdb");

    // The IO counts depend on the index layout, which data/fixtures keeps fixed.
    private readonly string _fixturePathV4 = Path.Combine(AppContext.BaseDirectory, "TestData", "fixtures", "ip2region_v4.xdb");

    [Theory]
    [InlineData("58.251.0.0", "v4")]
    [InlineData("58.251.255.255", "v4")]
    [InlineData("58.251.27.201", "v4")]
    [InlineData("114.114.114.114", "v4")]
    [InlineData("119.29.29.29", "v4")]
    [InlineData("223.5.5.5", "v4")]
    [InlineData("180.76.76.76", "v4")]
    [InlineData("8.8.8.8", "v4")]
    [InlineData("240e:3b7:3272:d8d0:db09:c067:8d59:539e", "v6")]
    [InlineData("240e:044d:2d00:0000:0000:0000:0000:0000", "v6")]
    public void TestSearchCachePolicies(string ip, string version)
    {
        var path = version == "v4" ? _xdbPathV4 : _xdbPathV6;
        var expected = SourceRegion(ip, version);
        var policies = new[] { CachePolicy.File, CachePolicy.VectorIndex, CachePolicy.Content };
        var regions = policies.Select(policy =>
        {
            using var searcher = new Searcher(policy, path);
            return (policy, region: searcher.Search(ip));
        });
        Assert.Equal(policies.Select(policy => (policy, region: (string?)expected)), regions);
    }

    [Fact]
    public void IoCount_File_Ok()
    {
        var searcher = new Searcher(CachePolicy.File, _fixturePathV4);
        searcher.Search("1.2.3.4");
        Assert.Equal(3, searcher.IoCount);

        searcher.Search("1.2.3.4");
        Assert.Equal(3, searcher.IoCount);

        searcher.Dispose();
    }

    [Fact]
    public void IoCount_Vector_Ok()
    {
        var searcher = new Searcher(CachePolicy.VectorIndex, _fixturePathV4);
        searcher.Search("1.2.3.4");
        Assert.Equal(2, searcher.IoCount);

        searcher.Search("1.2.3.4");
        Assert.Equal(2, searcher.IoCount);

        searcher.Dispose();
    }

    [Fact]
    public void IoCount_Content_Ok()
    {
        var searcher = new Searcher(CachePolicy.Content, _fixturePathV4);
        searcher.Search("1.2.3.4");
        Assert.Equal(0, searcher.IoCount);

        searcher.Search("1.2.3.4");
        Assert.Equal(0, searcher.IoCount);

        searcher.Dispose();
    }

    [Theory]
    [InlineData("58.251.255.255")]
    public void Search_Ip_Ok(string ipStr)
    {
        var fileSearcher = new Searcher(CachePolicy.File, _xdbPathV4);
        var ipAddress = IPAddress.Parse(ipStr);
        var region = fileSearcher.Search(ipAddress);
        Assert.Equal(SourceRegion(ipStr, "v4"), region);
    }

    [Theory]
    [InlineData("58.251.255.255")]
    public void AddIP2RegionService_Ok(string ipStr)
    {
        var expected = SourceRegion(ipStr, "v4");
        var services = new ServiceCollection();
        services.AddIP2RegionService(_xdbPathV4, CachePolicy.File);

        var provider = services.BuildServiceProvider();
        var searcher = provider.GetRequiredService<ISearcher>();
        var region = searcher.Search(ipStr);
        Assert.Equal(expected, region);

        searcher = provider.GetRequiredKeyedService<ISearcher>("IP2Region.Net");
        region = searcher.Search(ipStr);
        Assert.Equal(expected, region);
    }

    [Theory]
    [InlineData(CachePolicy.Content, "v4")]
    [InlineData(CachePolicy.VectorIndex, "v4")]
    [InlineData(CachePolicy.File, "v4")]
    [InlineData(CachePolicy.Content, "v6")]
    [InlineData(CachePolicy.VectorIndex, "v6")]
    [InlineData(CachePolicy.File, "v6")]
    public void TestBenchSearch(CachePolicy cachePolicy, string version)
    {
        var _xdbPath = version == "v4" ? _xdbPathV4 : _xdbPathV6;
        var searcher = new Searcher(cachePolicy, _xdbPath);
        var srcPath = Path.Combine(AppContext.BaseDirectory, "TestData", $"ip{version}_source.txt");

        foreach (var line in File.ReadLines(srcPath))
        {
            var ps = line.Trim().Split("|", 3);
            var sip = ps[0];
            var eip = ps[1];

            var s1 = searcher.Search(sip);
            var s2 = searcher.Search(eip);
            Assert.Equal(s1, ps[2]);
            Assert.Equal(s2, ps[2]);
        }
    }

    // Returns the region of the source range that covers ip.
    private static string SourceRegion(string ip, string version)
    {
        var target = IPAddress.Parse(ip).GetAddressBytes();
        var srcPath = Path.Combine(AppContext.BaseDirectory, "TestData", $"ip{version}_source.txt");
        foreach (var line in File.ReadLines(srcPath).Select(l => l.Trim()))
        {
            if (line.Length == 0 || line.StartsWith('#'))
            {
                continue;
            }

            var ps = line.Split("|", 3);
            if (ps.Length != 3
                || !IPAddress.TryParse(ps[0], out var start)
                || !IPAddress.TryParse(ps[1], out var end))
            {
                throw new FormatException($"invalid segment `{line}` in {srcPath}");
            }

            var sip = start.GetAddressBytes();
            var eip = end.GetAddressBytes();
            if (sip.Length == target.Length
                && sip.AsSpan().SequenceCompareTo(target) <= 0
                && target.AsSpan().SequenceCompareTo(eip) <= 0)
            {
                return ps[2];
            }
        }

        throw new InvalidOperationException($"{ip} is not covered by {srcPath}");
    }
}
