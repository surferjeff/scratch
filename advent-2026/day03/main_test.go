package main

import (
	"strings"
	"testing"
)

func TestCountSquaresSimple(t *testing.T) {
	input := strings.TrimSpace(`
		#.#
		...
		#.#`)

	got := CountSquares(input)
	want := 1
	if got != want {
		t.Errorf("CountSquares() = %d, want %d", got, want)
	}
}
