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
