package main

import (
	"fmt"
	"os"
	"slices"
	"strings"
)

func main() {
	input, err := os.ReadFile("input.txt")
	check(err)
	text := strings.TrimSpace(string(input))
	measure(text)
	sortKeys := [128]rune{}
	// Sort order maximizes distance.
	sortKeys['r'] = 0
	sortKeys['v'] = 1
	sortKeys['b'] = 2
	sortKeys['g'] = 3
	sortKeys['y'] = 4
	sortKeys['o'] = 5
	runes := []rune(text)
	slices.SortFunc(runes, func(a rune, b rune) int {
		x := sortKeys[a]
		y := sortKeys[b]
		if x < y {
			return -1
		} else if x > y {
			return 1
		} else {
			return 0
		}
	})
	longest := string(runes)
	measure(longest)
}

func measure(text string) {
	steps := "roygbv"
	i := 0
	total := 0
	for _, c := range text {
		for {
			i += 1
			total += 1
			if i >= len(steps) {
				i = 0
			}
			if c == rune(steps[i]) {
				break
			}
		}
	}
	fmt.Printf("total: %v\n", total)
}

func check(e error) {
	if e != nil {
		panic(e)
	}
}
