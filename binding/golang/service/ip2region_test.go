// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.

package service

import (
	"bufio"
	"errors"
	"fmt"
	"io"
	"os"
	"strings"
	"sync"
	"testing"

	"github.com/lionsoul2014/ip2region/binding/golang/xdb"
)

func TestConfigCreate(t *testing.T) {
	v4Config, err := NewV4Config(VIndexCache, "../../../data/ip2region_v4.xdb", 10)
	if err != nil {
		t.Fatalf("failed to create v4 config: %s", err)
	}

	v6Config, err := NewV6Config(VIndexCache, "../../../data/ip2region_v6.xdb", 10)
	if err != nil {
		t.Fatalf("failed to create v6 config: %s", err)
	}

	ip2region, err := NewIp2Region(v4Config, v6Config)
	if err != nil {
		t.Fatalf("failed to create ip2region service: %s", err)
	}

	v4Bytes, err := xdb.ParseIP("219.133.110.197")
	if err != nil {
		t.Fatal("invalid ipv4 address")
	}

	v6Bytes, err := xdb.ParseIP("240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6")
	if err != nil {
		t.Fatalf("invalid ipv6 address")
	}

	for i := 0; i < 20; i++ {
		v4Bytes = xdb.IPAddOne(v4Bytes)
		v6Bytes = xdb.IPAddOne(v6Bytes)
		v4Region, err := ip2region.Search(v4Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v4Bytes), err)
		}

		v6Region, err := ip2region.Search(v6Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v6Bytes), err)
		}

		fmt.Printf(
			"%2d->search(%s)=%s, search(%s)=%s\n",
			i, xdb.IP2String(v4Bytes), v4Region, xdb.IP2String(v6Bytes), v6Region,
		)
	}

	ip2region.Close()
	fmt.Print("ip2region closed gracefully")
}

func TestPathCreate(t *testing.T) {
	ip2region, err := NewIp2RegionWithPath("../../../data/ip2region_v4.xdb", "../../../data/ip2region_v6.xdb")
	if err != nil {
		t.Fatalf("failed to create ip2region with path: %s", err)
	}

	v4Bytes, err := xdb.ParseIP("219.133.110.197")
	if err != nil {
		t.Fatal("invalid ipv4 address")
	}

	v6Bytes, err := xdb.ParseIP("240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6")
	if err != nil {
		t.Fatalf("invalid ipv6 address")
	}

	for i := 0; i < 20; i++ {
		v4Bytes = xdb.IPAddOne(v4Bytes)
		v6Bytes = xdb.IPAddOne(v6Bytes)
		v4Region, err := ip2region.Search(v4Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v4Bytes), err)
		}

		v6Region, err := ip2region.Search(v6Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v6Bytes), err)
		}

		fmt.Printf(
			"%2d->search(%s)=%s, search(%s)=%s\n",
			i, xdb.IP2String(v4Bytes), v4Region, xdb.IP2String(v6Bytes), v6Region,
		)
	}

	ip2region.Close()
	fmt.Print("ip2region closed gracefully")
}

func TestInMemSearch(t *testing.T) {
	v4Config, err := NewV4Config(BufferCache, "../../../data/ip2region_v4.xdb", 10)
	if err != nil {
		t.Fatalf("failed to create v4 config: %s", err)
	}

	v6Config, err := NewV6Config(BufferCache, "../../../data/ip2region_v6.xdb", 10)
	if err != nil {
		t.Fatalf("failed to create v6 config: %s", err)
	}

	ip2region, err := NewIp2Region(v4Config, v6Config)
	if err != nil {
		t.Fatalf("failed to create ip2region service: %s", err)
	}

	v4Bytes, err := xdb.ParseIP("219.133.110.197")
	if err != nil {
		t.Fatal("invalid ipv4 address")
	}

	v6Bytes, err := xdb.ParseIP("240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6")
	if err != nil {
		t.Fatalf("invalid ipv6 address")
	}

	for i := 0; i < 20; i++ {
		v4Bytes = xdb.IPAddOne(v4Bytes)
		v6Bytes = xdb.IPAddOne(v6Bytes)
		v4Region, err := ip2region.Search(v4Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v4Bytes), err)
		}

		v6Region, err := ip2region.Search(v6Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v6Bytes), err)
		}

		fmt.Printf(
			"%2d->search(%s)=%s, search(%s)=%s\n",
			i, xdb.IP2String(v4Bytes), v4Region, xdb.IP2String(v6Bytes), v6Region,
		)
	}

	ip2region.Close()
	fmt.Print("ip2region closed gracefully")
}

func TestV4Only(t *testing.T) {
	v4Config, err := NewV4Config(NoCache, "../../../data/ip2region_v4.xdb", 10)
	if err != nil {
		t.Fatalf("failed to create v4 config: %s", err)
	}

	ip2region, err := NewIp2Region(v4Config, nil)
	if err != nil {
		t.Fatalf("failed to create ip2region service: %s", err)
	}

	v4Bytes, err := xdb.ParseIP("219.133.110.197")
	if err != nil {
		t.Fatal("invalid ipv4 address")
	}

	v6Bytes, err := xdb.ParseIP("240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6")
	if err != nil {
		t.Fatalf("invalid ipv6 address")
	}

	for i := 0; i < 10; i++ {
		v4Bytes = xdb.IPAddOne(v4Bytes)
		v6Bytes = xdb.IPAddOne(v6Bytes)
		v4Region, err := ip2region.Search(v4Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v4Bytes), err)
		}

		v6Region, err := ip2region.Search(v6Bytes)
		if err != nil {
			t.Fatalf("failed to search(%s): %s", xdb.IP2String(v6Bytes), err)
		}

		fmt.Printf(
			"%2d->search(%s)=%s, search(%s)=%s\n",
			i, xdb.IP2String(v4Bytes), v4Region, xdb.IP2String(v6Bytes), v6Region,
		)
	}

	ip2region.Close()
	fmt.Print("ip2region closed gracefully")
}

func TestConcurrentCall(t *testing.T) {
	v4Config, err := NewV4Config(VIndexCache, "../../../data/ip2region_v4.xdb", 15)
	if err != nil {
		t.Fatalf("failed to create v4 config: %s", err)
	}

	v6Config, err := NewV6Config(VIndexCache, "../../../data/ip2region_v6.xdb", 15)
	if err != nil {
		t.Fatalf("failed to create v6 config: %s", err)
	}

	v4Bytes, err := xdb.ParseIP("1.2.3.4")
	if err != nil {
		t.Fatal("invalid ipv4 address")
	}

	v6Bytes, err := xdb.ParseIP("240e:3b7:3275:f090:d2a3:7d1a:dd90:c3b6")
	if err != nil {
		t.Fatalf("invalid ipv6 address")
	}

	v4Region := sourceRegion(t, "../../../data/ipv4_source.txt", v4Bytes)
	v6Region := sourceRegion(t, "../../../data/ipv6_source.txt", v6Bytes)
	// Different regions let the searches below tell the address families apart.
	if v4Region == "" || v6Region == "" || v4Region == v6Region {
		t.Fatalf("source regions = %q (IPv4), %q (IPv6), want two different non-empty regions", v4Region, v6Region)
	}

	fmt.Printf("v4Config: %s\n", v4Config)
	fmt.Printf("v6Config: %s\n", v6Config)
	ip2region, err := NewIp2Region(v4Config, v6Config)
	if err != nil {
		t.Fatalf("failed to create ip2region service: %s", err)
	}

	defer ip2region.Close()
	const coroutines = 100
	var wg sync.WaitGroup
	for i := 0; i < coroutines; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			for i := 0; i < 5000; i++ {
				ipBytes, want := v4Bytes, v4Region
				if i%2 == 1 {
					ipBytes, want = v6Bytes, v6Region
				}

				region, err := ip2region.Search(ipBytes)
				if err != nil {
					t.Errorf("Search(%s) returned unexpected error: %v", xdb.IP2String(ipBytes), err)
					return
				}

				if region != want {
					t.Errorf("Search(%s) = %q, want %q", xdb.IP2String(ipBytes), region, want)
					return
				}
			}
		}()
	}

	wg.Wait()
}

// sourceRegion returns the region of the range in srcFile that covers ip.
func sourceRegion(t *testing.T, srcFile string, ip []byte) string {
	t.Helper()
	handle, err := os.Open(srcFile)
	if err != nil {
		t.Fatalf("failed to open %s: %v", srcFile, err)
	}
	defer handle.Close()

	reader := bufio.NewReader(handle)
	for {
		line, err := reader.ReadString('\n')
		if err != nil && !errors.Is(err, io.EOF) {
			t.Fatalf("failed to read %s: %v", srcFile, err)
		}

		if l := strings.TrimSpace(line); l != "" && l[0] != '#' {
			ps := strings.SplitN(l, "|", 3)
			if len(ps) != 3 {
				t.Fatalf("invalid segment %q in %s", l, srcFile)
			}

			sip, sErr := xdb.ParseIP(ps[0])
			eip, eErr := xdb.ParseIP(ps[1])
			if sErr != nil || eErr != nil {
				t.Fatalf("invalid segment %q in %s", l, srcFile)
			}

			if len(sip) == len(ip) && xdb.IPCompare(sip, ip) <= 0 && xdb.IPCompare(ip, eip) <= 0 {
				return ps[2]
			}
		}

		if errors.Is(err, io.EOF) {
			t.Fatalf("%s is not covered by %s", xdb.IP2String(ip), srcFile)
		}
	}
}
