package main

import (
	"fmt"
	"testing"
)

func TestParse(t *testing.T) {
	input := `
3-4, 5
5-6
`
	edges := ParseInput(input)
	fmt.Println(edges)
}

func TestSample(t *testing.T) {
	input := `
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
`
	edges := ParseInput(input)
	middle := FindMiddle(edges)
	fmt.Printf("middle: %v\n", middle)
}

func TestGrid(t *testing.T) {
	input := `
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
`
	links := ParseInput(input)
	grid := BuildGrid(links)
	grid.print()
	fmt.Println()

	flipX := grid.flipX()
	flipX.print()
	fmt.Println()

	flipY := grid.flipY()
	flipY.print()
	fmt.Println()

	flipXY := flipX.flipY()
	flipXY.print()
	fmt.Println()
}
