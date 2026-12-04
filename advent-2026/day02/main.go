package main

import (
	"fmt"
	"os"
	"strings"
)

func main() {
	input, err := os.ReadFile("input.txt")
	check(err)
	text := strings.TrimSpace(string(input))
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
