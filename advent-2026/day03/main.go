package main

import (
	"fmt"
	"math/bits"
	"os"
	"strings"
	"time"
)

func main() {
	bytes, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	start := time.Now()
	count := CountSquares(string(bytes))
	fmt.Printf("CountSquares count: %v (took %v)\n", count, time.Since(start))
	start = time.Now()
	count = CountSkewedSquares(string(bytes))
	fmt.Printf("CountSquares count: %v (took %v)\n", count, time.Since(start))
}

type Point struct {
	row, col int
}

type Slope struct {
	dcol, drow int
}

func CountSkewedSquares(text string) int {
	lines := strings.Split(strings.TrimSpace(text), "\n")
	points := make([]Point, 0, 1024)
	for row, line := range lines {
		for col, c := range strings.TrimSpace(line) {
			if c == '#' {
				points = append(points, Point{row, col})
			}
		}
	}
	slopes := make(map[Slope][]Point)
	for i, a := range points {
		for j := i + 1; j < len(points); j++ {
			b := points[j]
			slope := Slope{
				dcol: a.col - b.col,
				drow: a.row - b.row,
			}
			slopes[slope] = append(slopes[slope], a)
		}
	}
	count := 0
	for slope, pointList := range slopes {
		points := make(map[Point]bool, len(pointList))
		for _, point := range pointList {
			points[point] = true
		}
		for _, point := range pointList {
			match := Point{
				row: point.row + slope.dcol,
				col: point.col - slope.drow,
			}
			if points[match] {
				count += 1
			}
		}
	}
	return count >> 1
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
