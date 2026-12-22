package main

import (
	"fmt"
	"testing"
)

func expectPrintTime(t *testing.T, grid Grid, expected int) {
	printTime := calculatePrintTime(grid)
	if printTime != expected {
		fmt.Printf("Print time: %v micoseconds, expected %v\n\n", printTime, expected)
		t.Fail()
	}

}

func TestSimple(t *testing.T) {
	text := `
...
.#.
...
`
	grid := GridFromText(text)
	fillGrid(&grid)
	printGrid(grid)
	expectPrintTime(t, grid, 50104)
	n := CountCircuits(grid)
	if 1 != n {
		panic(fmt.Sprintf("Expected 1, got %d", n))
	}

	grid = GridFromText(text)
	if !CompleteCircuit(grid) {
		panic("Failed to complete circuit.")
	}
	fmt.Println()
	printGrid(grid)
	fmt.Println()
}

func TestCompleteCircuit(t *testing.T) {
	text := `
F.
.J
`
	grid := GridFromText(text)

	if !CompleteCircuit(grid) {
		panic("Failed to complete circuit.")
	}
	fmt.Println()
	printGrid(grid)
	fmt.Println()
}

func Test2(t *testing.T) {
	text := `
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
`
	grid := GridFromText(text)
	fillGrid(&grid)
	printGrid(grid)
	expectPrintTime(t, grid, 1853455)
	n := CountCircuits(grid)
	if 0 != n {
		panic(fmt.Sprintf("Expected 0, got %d", n))
	}
	if false {
		if !CompleteCircuit(grid) {
			panic("Failed to complete circuit.")
		}
		fmt.Println()
		printGrid(grid)
		fmt.Println()
	}
}
