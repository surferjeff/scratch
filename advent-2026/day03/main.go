package main

import (
	"math/bits"
	"os"
	"strings"
)

func main() {
	bytes, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	text := string(bytes)
	lines := strings.Split(text, "\n")
	squareCount := 0
	width := len(strings.TrimSpace(lines[0]))
	ups := make([]BitVec, width)
	upLefts := make([]BitVec, width)
	for i, line := range lines {
		line = strings.TrimSpace(line)
		var left BitVec
		nextUps := make([]BitVec, 0, width)
		nextUpLefts := make([]BitVec, 0, width)
		for j, c := range line {
			isTree := c == '#'
			if isTree {
				anded := AndVecs(&left, &ups[j], &upLefts[j], min(i, j))
				squareCount += anded.CountOnes()
			}
			left.Push(isTree)
			up.Push(isTree)
			upLeft.Push(isTree)
		}
	}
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
