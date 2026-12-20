package day09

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
}
