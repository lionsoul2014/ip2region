<?php
// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.
//
// @Author Lion <chenxin619315@gmail.com>
// @Date   2022/06/22

require 'Searcher.class.php';
use \ip2region\xdb\Util;
use \ip2region\xdb\Searcher;
use \ip2region\xdb\IPv4;
use \ip2region\xdb\IPv6;

// check and get the function to run
if($argc < 2) {
    throw new Exception("please specified the function name");
}

$func_name = trim($argv[1]);

$basePath = dirname(dirname(dirname(dirname(__FILE__))));

function testLoadHeader() {
    global $basePath;
    $header = Util::loadHeaderFromFile("{$basePath}/data/ip2region_v4.xdb");
    if ($header == null) {
        throw new Exception("failed to load header from file");
    }

    printf("header loaded: ");
    print_r($header);
}

function testLoadVectorIndex() {
    global $basePath;
    $vIndex = Util::loadVectorIndexFromFile("{$basePath}/data/ip2region_v4.xdb");
    if ($vIndex == null) {
        throw new Exception("failed to load vector index from file");
    }

    printf("vector index loaded: length=%d\n", strlen($vIndex));
}

function testLoadContent() {
    global $basePath;
    $cBuff = Util::loadContentFromFile("{$basePath}/data/ip2region_v4.xdb");
    if ($cBuff == null) {
        throw new Exception("failed to load content from file");
    }

    printf("content loaded, length=%d\n", strlen($cBuff));
}

function testParseIP() {
    $ips = [
        // IPv4
        "1.0.0.1", 
        "192.168.1.100",
        "121.35.184.170",

        "xx.xx.1.100",

        // IPv6
        "3000::",
        "240e:87c:71a:639a:3dff:ffff:ffff:ffff",
        "240e:87c:71a:c877:900::"
    ];

    foreach ($ips as $ip) {
        $bytes = Util::parseIP($ip);
        if ($bytes == NULL) {
            printf("invalid ip address: `%s`\n", $ip);
            continue;
        }

        // for ($i = 0; $i < strlen($bytes); $i++) {
        //     printf("%d: []: %s, ord: %d\n", $i, $bytes[$i], ord($bytes[$i]));
        // }

        printf("bytes: %s (%s), address: %s\n", bin2hex($bytes), gettype($bytes), Util::ipToString($bytes));
    }
}

function testIPCompare() {
    $ipPairs = [
        ["1.0.0.0", "1.0.0.1"],
        ["192.168.1.101", "192.168.1.90"],
        ["219.133.111.87", "114.114.114.114"],
        ["1.0.4.0", "1.0.1.0"],
        ["1.0.4.0", "1.0.3.255"],
        ["2000::", "2000:ffff:ffff:ffff:ffff:ffff:ffff:ffff"],
        ["2001:4:112::", "2001:4:112:ffff:ffff:ffff:ffff:ffff"],
        ["ffff::", "2001:4:ffff:ffff:ffff:ffff:ffff:ffff"]
    ];

    foreach ($ipPairs as $ips) {
        $ip1 = Util::parseIP($ips[0]);
        $ip2 = Util::parseIP($ips[1]);
        printf("ipCompare(%s, %s): %d\n", Util::ipToString($ip1), Util::ipToString($ip2), Util::ipSubCompare($ip1, $ip2, 0));
    }
}

function testAttributes() {
    printf("IPv4VersioNo: %d\n", \ip2region\xdb\IPv4VersionNo);
    printf("IPv6VersioNo: %d\n", \ip2region\xdb\IPv6VersionNo);
    printf("IPv4 Object: %s\n", IPv4::default());
    printf("IPv6 Object: %s\n", IPv6::default());
}

function testVersionFromNameAndFileErrors() {
    foreach (["v4", "V4", "ipv4", "IPv4", "IPV4"] as $name) {
        $v = Util::versionFromName($name);
        if ($v->id !== \ip2region\xdb\IPv4VersionNo) {
            throw new Exception("expected IPv4 for `{$name}`, got {$v}");
        }
    }

    foreach (["v6", "V6", "ipv6", "IPv6", "IPV6"] as $name) {
        $v = Util::versionFromName($name);
        if ($v->id !== \ip2region\xdb\IPv6VersionNo) {
            throw new Exception("expected IPv6 for `{$name}`, got {$v}");
        }
    }

    $missing = sys_get_temp_dir() . '/ip2region-missing-' . getmypid() . '.xdb';
    set_error_handler(static function (): bool {
        return true;
    });
    try {
        $err = Util::verifyFromFile($missing);
        if ($err === null || $err === '') {
            throw new Exception("expected non-empty error from verifyFromFile for missing file");
        }

        $caught = null;
        try {
            Searcher::newWithFileOnly(IPv4::default(), $missing);
        } catch (Exception $e) {
            $caught = $e;
        }
        if ($caught === null || strpos($caught->getMessage(), $missing) === false) {
            throw new Exception("expected Exception containing missing path, got " . var_export($caught, true));
        }
    } finally {
        restore_error_handler();
    }

    printf("versionFromName and missing-file checks passed\n");
}


if (!function_exists($func_name)) {
    throw new Exception("function {$func_name} not found");
}

printf("calling {$func_name} ... \n");
$now = Util::now();
$func_name();
$cost = Util::now() - $now;
printf("done, cost: %0.5f ms\n", $cost);