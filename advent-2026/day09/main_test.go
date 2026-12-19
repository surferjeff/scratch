package day09

import "testing"

func TestSimple(t *testing.T) {
	text := `
...
.#.
...
`
	grid := GridFromText(text)
	fillGrid(&grid)
	printGrid(grid)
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
}
