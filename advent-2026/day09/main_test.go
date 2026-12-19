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
