package main

import (
	"fmt"
	"math"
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
	count = CountSkewedSquares(string(bytes))
	fmt.Printf("count: %v\n", count)
}

type Point struct {
	row, col int
}

type Segment struct {
	// Keeping length and slope is redundant.
	lengthSquared int
	slope         Slope
}

type Slope struct {
	dcol, drow int
}

// gcd returns the greatest common divisor of a and b using Euclid's algorithm.
func gcd(a, b int) int {
	for b != 0 {
		a, b = b, a%b
	}
	if a < 0 {
		return -a
	}
	return a
}

func SlopeFrom(dcol, drow int) Slope {
	if dcol == 0 {
		return Slope{0, 1}
	}
	if drow == 0 {
		return Slope{1, 0}
	}
	divisor := gcd(drow, dcol)
	drow /= divisor
	dcol /= divisor
	if drow < 0 {
		drow = -drow
		dcol = -dcol
	}
	return Slope{dcol: dcol, drow: drow}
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
	segments := make(map[Segment][]Point)
	for i, a := range points {
		for j := i + 1; j < len(points); j++ {
			b := points[j]
			drow := b.row - a.row
			dcol := b.col - a.col
			slope := SlopeFrom(dcol, drow)
			lengthSquared := drow*drow + dcol*dcol
			segment := Segment{lengthSquared, slope}
			segments[segment] = append(segments[segment], a)
		}
	}
	for segment, pointList := range segments {
		points := make(map[Point]bool, len(pointList))
		for _, point := range pointList {
			points[point] = true
		}
		length := math.Sqrt(float64(segment.lengthSquared))
		inv := segment.slope.inverse()
		for _, point := range pointList {
			match := Point {
				col: point.col + length * inv.drow
			}
		}

	}
	return len(segments)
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
