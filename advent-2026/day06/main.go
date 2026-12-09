package main

import (
	"fmt"
	"strings"
)

func ParseInput(input string) map[int][]int {
	edges := make(map[int][]int)
	lines := strings.Split(input, "\n")
	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		numbers := strings.Split(line, "-")
		var a int
		fmt.Sscan(numbers[0], &a)
		numbers = strings.Split(numbers[1], ",")
		for _, n := range numbers {
			var b int
			fmt.Sscan(n, &b)
			edges[a] = append(edges[a], b)
			edges[b] = append(edges[b], a)
		}
	}
	return edges
}

func FindMiddle(edges map[int][]int) int {
	var edgeNodes []int
	var nextGen map[int]bool
	for key, val := range edges {
		if len(val) == 3 {
			edgeNodes = append(edgeNodes, key)
		}
	}
}
