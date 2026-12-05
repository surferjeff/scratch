package main

import (
	"fmt"
	"math/bits"
	"os"
	"strings"
)

func main() {
	bytes, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	count := CountSquares(string(bytes))
	fmt.Printf("count: %v\n", count)
}

func CountSquares(text string) int {
	lines := strings.Split(strings.TrimSpace(text), "\n")
	squareCount := 0
	width := len(strings.TrimSpace(lines[0]))
	ups := make([]BitVec, width)
	upLefts := make([]BitVec, width)
	nextUpLefts := make([]BitVec, width)
	for i, line := range lines {
		line = strings.TrimSpace(line)
		var left BitVec
		for j, c := range line {
			isTree := c == '#'
			if j > 0 && isTree {
				anded := AndVecs(&left, &ups[j], &upLefts[j-1], min(i, j))
				squareCount += anded.CountOnes()
			}
			ups[j].Push(isTree)

			var diag BitVec
			if j > 0 {
				diag = upLefts[j-1]
			}
			diag.Push(isTree)
			nextUpLefts[j] = diag

			left.Push(isTree)
		}
		upLefts, nextUpLefts = nextUpLefts, upLefts
	}
	return squareCount
}

type BitVec struct {
	a uint64
	b uint64
	c uint64
}

func (vec *BitVec) Push(bit bool) {
	n := uint64(0)
	if bit {
		n = 1
	}
	b0 := vec.a >> 63
	vec.a = (vec.a << 1) | n
	c0 := vec.b >> 63
	vec.b = (vec.b << 1) | b0
	vec.c = (vec.c << 1) | c0
}

func (vec *BitVec) CountOnes() int {
	return bits.OnesCount64(vec.a) + bits.OnesCount64(vec.b) + bits.OnesCount64(vec.c)
}

func AndVecs(x, y, z *BitVec, bitCount int) BitVec {
	var result BitVec
	const fullMask = ^uint64(0)
	result.a = x.a & y.a & z.a & (fullMask >> max(0, 64-bitCount))
	result.b = x.b & y.b & z.b & (fullMask >> max(0, 128-bitCount))
	result.c = x.c & y.c & z.c & (fullMask >> max(0, 192-bitCount))
	return result
}
