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
