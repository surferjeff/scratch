package main

import (
	"slices"
	"testing"
)

const sample = `
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359    
`

func TestSample(t *testing.T) {
	expected := 3545
	got := EvalText(sample, 2026)
	if expected != got {
		t.Logf("Expected %d, got %d.", expected, got)
		t.Fail()
	}
}

func test2(t *testing.T, n int) {
	expected := 2026
	got := EvalText(sample, n)
	if expected != got {
		t.Logf("Expected %d, got %d.", expected, got)
		t.Fail()
	}
}

func Test2(t *testing.T) {
	ns := []int{412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
		448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
		478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507}
	for _, n := range ns {
		test2(t, n)
	}
	solutions := SolvePart2(sample, 2026)
	if len(solutions) != len(ns) {
		t.Fatalf("expected %d solutions, got %d", len(ns), len(solutions))
	}
	for i := range solutions {
		if solutions[i] != ns[i] {
			t.Fatalf("at index %d: expected %d, got %d", i, ns[i], solutions[i])
		}
	}
	_ = slices.Equal(solutions, ns)
}
