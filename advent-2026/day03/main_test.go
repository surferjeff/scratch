package main

import (
	"strings"
	"testing"
)

func testCountSquares(t *testing.T, input string, expect int) {
	got := CountSquares(strings.TrimSpace(input))
	if got != expect {
		t.Errorf("CountSquares() = %d, want %d", got, expect)
	}
}

func testCountSkewedSquares(t *testing.T, input string, expect int) {
	got := CountSkewedSquares(strings.TrimSpace(input))
	if got != expect {
		t.Errorf("CountSquares() = %d, want %d", got, expect)
	}
}

func TestCountSquaresSimple(t *testing.T) {
	testCountSquares(t, `
		#.#
		...
		#.#`, 1)
}

func TestCountSquaresFull(t *testing.T) {
	testCountSquares(t, `
		###
		###
		###`, 5)
}

func TestCountSquaresOverlapping(t *testing.T) {
	testCountSquares(t, `
		##.
		###
		.##`, 2)
}

func TestCountSquaresNone(t *testing.T) {
	testCountSquares(t, `
		##.
		#.#
		.##`, 0)
}

func TestCountSkewedSquaresSimple(t *testing.T) {
	testCountSkewedSquares(t, `
		#.#
		...
		#.#`, 1)
}

func TestCountSkewedSquaresDiamond(t *testing.T) {
	testCountSkewedSquares(t, `
		.#.
		#.#
		.#.`, 1)
}

func TestCountSkewedSquares3(t *testing.T) {
	testCountSkewedSquares(t, `
.#...
....#
.....
#....
...#.
`, 1)
}

func TestCountSkewedSquares6(t *testing.T) {
	testCountSkewedSquares(t, `
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
`, 6)
}
