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
	printGrid(grid)
	FillGrid(&grid)
	printGrid(grid)
	expectPrintTime(t, grid, 50104)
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
	FillGrid(&grid)
	printGrid(grid)
	expectPrintTime(t, grid, 1853455)
}

func TestPart2Example1(t *testing.T) {
	text := `
...#..
......
F...F.
L..7..
......
...#..
`
	grid := GridFromText(text)
	SolvePart2(&grid)
	printGrid(grid)
	expectPrintTime(t, grid, 662985)
}

func TestPart2Example2(t *testing.T) {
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
	SolvePart2(&grid)
	expectPrintTime(t, grid, 2663193)
}
