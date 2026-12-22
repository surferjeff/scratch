package main

import (
	"fmt"
	"testing"
)

func TestSimple(t *testing.T) {
	text := `
...
.#.
...
`
	grid := GridFromText(text)
	fillGrid(&grid)
	printGrid(grid)
	fmt.Printf("Print time: %v micoseconds\n\n", calculatePrintTime(grid))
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

func TestAnother(t *testing.T) {
	text := `
...-.
.#...
.....
`
	grid := GridFromText(text)
	fillGrid(&grid)
	printGrid(grid)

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
	fmt.Printf("Print time: %v micoseconds\n\n", calculatePrintTime(grid))
	n := CountCircuits(grid)
	if 0 != n {
		panic(fmt.Sprintf("Expected 0, got %d", n))
	}
	if !CompleteCircuit(grid) {
		panic("Failed to complete circuit.")
	}
	fmt.Println()
	printGrid(grid)
	fmt.Println()

}
