// Copyright 2022 The Ip2Region Authors. All rights reserved.
// Use of this source code is governed by a Apache2.0-style
// license that can be found in the LICENSE file.

// ---
// Ip2Region database v2.0 searcher.
// @Note this is a Not thread safe implementation.
//
// @Author Lion <chenxin619315@gmail.com>
// @Date   2022/06/16

package xdb

import (
	"encoding/binary"
	"fmt"
	"io"
	"os"
)

type readFunc func(int64, []byte, int) ([]byte, error)
type Searcher struct {
	version  *Version
	dbReader io.ReadSeekCloser

	ioCount int

	// use it only when this feature enabled.
	// Preload the vector index will reduce the number of IO operations
	// thus speedup the search process
	vectorIndex []byte

	// content buffer.
	// running with the whole xdb file cached
	contentBuff []byte
}

func NewWithFileOnly(version *Version, dbFile string) (*Searcher, error) {
	return NewSearcher(version, dbFile, nil, nil)
}

func NewWithVectorIndex(version *Version, dbFile string, vIndex []byte) (*Searcher, error) {
	return NewSearcher(version, dbFile, vIndex, nil)
}

func NewWithBuffer(version *Version, cBuff []byte) (*Searcher, error) {
	return NewWithReader(version, nil, nil, cBuff)
}

func NewSearcher(version *Version, dbFile string, vIndex []byte, cBuff []byte) (*Searcher, error) {
	var err error
	var handle *os.File

	// check and open the xdb binary file
	if len(dbFile) > 1 {
		handle, err = os.OpenFile(dbFile, os.O_RDONLY, 0600)
		if err != nil {
			return nil, err
		}
	}

	return NewWithReader(version, handle, vIndex, cBuff)
}

func NewWithReader(version *Version, dbReader io.ReadSeekCloser, vIndex []byte, cBuff []byte) (*Searcher, error) {
	// assert the vector index
	if vIndex != nil {
		if len(vIndex) != VectorIndexBytes {
			return nil, fmt.Errorf("invalid vector index with bytes != %d", VectorIndexBytes)
		}
	}

	// assert the content buffer
	if cBuff != nil {
		if len(cBuff) <= XdbBufferMinBytes {
			return nil, fmt.Errorf("invalid content buffer with bytes <= %d", XdbBufferMinBytes)
		}
	}

	// init the searcher
	if cBuff != nil {
		return &Searcher{
			version:     version,
			dbReader:    nil,
			vectorIndex: nil,
			contentBuff: cBuff,
		}, nil
	} else {
		return &Searcher{
			version:     version,
			dbReader:    dbReader,
			vectorIndex: vIndex,
			contentBuff: nil,
		}, nil
	}
}

func (s *Searcher) Close() {
	if s.dbReader != nil {
		err := s.dbReader.Close()
		if err != nil {
			// do error log here ?
		}
	}
}

// IPVersion return the ip version
func (s *Searcher) IPVersion() *Version {
	return s.version
}

// GetIOCount return the global io count for the last search
func (s *Searcher) GetIOCount() int {
	return s.ioCount
}

// Search the region for the specified string or bytes ip address
func (s *Searcher) Search(ip any) (string, error) {
	var err error
	var ipBytes []byte
	switch v := ip.(type) {
	case string:
		ipBytes, err = ParseIP(v)
		if err != nil {
			return "", fmt.Errorf("parse ip %s: %w", v, err)
		}
	case []byte:
		ipBytes = v
	default:
		return "", fmt.Errorf("invalid ip value type %s", v)
	}

	// ip version check
	if len(ipBytes) != s.version.Bytes {
		return "", fmt.Errorf("invalid ip address(%s expected)", s.version.Name)
	}

	// reset the global ioCount
	s.ioCount = 0

	// locate the segment index block based on the vector index
	var il0, il1 = int(ipBytes[0]), int(ipBytes[1])
	var idx = il0*VectorIndexCols*VectorIndexSize + il1*VectorIndexSize
	var sPtr, ePtr = uint32(0), uint32(0)
	if s.vectorIndex != nil {
		sPtr = binary.LittleEndian.Uint32(s.vectorIndex[idx:])
		ePtr = binary.LittleEndian.Uint32(s.vectorIndex[idx+4:])
	} else if s.contentBuff != nil {
		sPtr = binary.LittleEndian.Uint32(s.contentBuff[HeaderInfoLength+idx:])
		ePtr = binary.LittleEndian.Uint32(s.contentBuff[HeaderInfoLength+idx+4:])
	} else {
		// read the vector index block
		var buff = make([]byte, VectorIndexSize)
		_, err := s.readFromHandle(int64(HeaderInfoLength+idx), buff, len(buff))
		if err != nil {
			return "", fmt.Errorf("read vector index block at %d: %w", HeaderInfoLength+idx, err)
		}

		sPtr = binary.LittleEndian.Uint32(buff)
		ePtr = binary.LittleEndian.Uint32(buff[4:])
	}

	// fmt.Printf("sPtr=%d, ePtr=%d\n", sPtr, ePtr)
	// @Note: ptr validate, zero ptr means source data missing
	// so we could just stop here and return an empty string.
	if sPtr == 0 || ePtr == 0 {
		return "", nil
	}

	// define the reader
	var readData readFunc
	var readBuff []byte
	var segIndexSize = s.version.SegmentIndexSize
	if s.contentBuff != nil {
		readData = s.readFromBuffer
	} else {
		readData = s.readFromHandle
		readBuff = make([]byte, segIndexSize)
	}

	// binary search the segment index to get the region
	var bytes, dBytes = len(ipBytes), len(ipBytes) << 1
	var dataLen, dataPtr = 0, uint32(0)
	var l, h = 0, int((ePtr - sPtr) / uint32(segIndexSize))
	for l <= h {
		m := (l + h) >> 1
		p := sPtr + uint32(m*segIndexSize)

		// read the data
		buff, err := readData(int64(p), readBuff, segIndexSize)
		if err != nil {
			return "", fmt.Errorf("read segment index at %d: %w", p, err)
		}

		// decode the data step by step to reduce the unnecessary operations
		if s.version.IPCompare(ipBytes, buff[0:bytes]) < 0 {
			h = m - 1
		} else if s.version.IPCompare(ipBytes, buff[bytes:dBytes]) > 0 {
			l = m + 1
		} else {
			dataLen = int(binary.LittleEndian.Uint16(buff[dBytes:]))
			dataPtr = binary.LittleEndian.Uint32(buff[dBytes+2:])
			break
		}
	}

	// fmt.Printf("dataLen: %d, dataPtr: %d\n", dataLen, dataPtr)
	if dataLen == 0 {
		return "", nil
	}

	// load and return the region data
	var regionBuff []byte
	if s.contentBuff == nil {
		regionBuff = make([]byte, dataLen)
	}

	buff, err := readData(int64(dataPtr), regionBuff, dataLen)
	if err != nil {
		return "", fmt.Errorf("read region at %d: %w", dataPtr, err)
	}

	return string(buff), nil
}

// Read from content buffer without copy
func (s *Searcher) readFromBuffer(offset int64, _ []byte, bytes int) ([]byte, error) {
	if offset < HeaderInfoLength {
		return nil, fmt.Errorf("invalid reader offset(%d) < %d", offset, HeaderInfoLength)
	}

	// offset + length should less than the xdb buffer length.
	var idx = int(offset) + bytes
	if idx > len(s.contentBuff) {
		return nil, fmt.Errorf("heap-buffer-overflow with offset > buffer length(%d)", len(s.contentBuff))
	}

	return s.contentBuff[int(offset):idx], nil
}

// Read from file handle to specified buffer
func (s *Searcher) readFromHandle(offset int64, buff []byte, _ int) ([]byte, error) {
	if offset < HeaderInfoLength {
		return nil, fmt.Errorf("invalid reader offset(%d) < %d", offset, HeaderInfoLength)
	}

	_, err := s.dbReader.Seek(offset, 0)
	if err != nil {
		return nil, fmt.Errorf("seek to %d: %w", offset, err)
	}

	s.ioCount++
	rLen, err := s.dbReader.Read(buff)
	if err != nil {
		return nil, fmt.Errorf("handle read: %w", err)
	}

	if rLen != len(buff) {
		return nil, fmt.Errorf("incomplete read: readed bytes should be %d", len(buff))
	}

	return buff, nil
}
