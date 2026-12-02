:globe_with_meridians: [中文简体](README_zh.md) | [English](README.md)

# ip2region xdb python 生成实现


# cli 命令

```
# 切换到python maker 根目录
> python main.py
ip2region xdb maker
main.py [command] [command options]
Command:
  gen      generate the binary db file
```

# `xdb` 数据生成

通过 `python main.py gen` 命令生成 xdb 二进制文件:
```
➜  python git:(v2.0_xdb) ✗ python main.py gen
main.py gen [command options]
options:
 --src string          source ip text file path
 --dst string          destination binary xdb file path
 --log-level string    set the log level, options: debug/info/warn/error
```

例如，使用默认的 data/ipv4_source.txt 作为源数据，生成一个 ip2region_v4.xdb 到当前目录：
```
➜  python git:(v2.0_xdb) ✗ python main.py gen --src=../../data/ipv4_source.txt --dst=./ip2region_v4.xdb
# 运行时会输出各阶段日志，看到类似如下输出表示运行结束；加上 --log-level=debug 可以输出每个数据段和地区信息
...
2022-07-13 19:58:00,540-root-238-INFO - write done, dataBlocks: 13804, indexBlocks: (683591, 720221), indexPtr: (982904, 11065984)
2022-07-13 19:58:00,540-root-63-INFO - Done, elapsed: 3m3s
```


# `xdb` 数据查询 和 bench 测试

基于xdb 格式的查询功能和测试见 ip2region [binding](../../binding)
