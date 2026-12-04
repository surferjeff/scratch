package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	bytes, err := os.ReadFile("input.txt")
	check(err)
	text := string(bytes)
	lines := strings.Split(text, "\n")
	counts := make(map[int]int)
	for _, line := range lines {
		trimmed := strings.TrimSpace(line)
		if trimmed == "" {
			continue
		}
		n, err := strconv.Atoi(trimmed)
		if err != nil {
			continue
		}
		counts[n] += 1
	}

	type Pair struct {
		Count int
		N     int
	}

	// Create array of three pairs, initialized to all zeros.
	topThree := [3]Pair{}
	for n, count := range counts {
		if count > topThree[2].Count {
			topThree[2] = Pair{N: n, Count: count}
		}
		if count > topThree[1].Count {
			topThree[1], topThree[2] = topThree[2], topThree[1]
		}
		if count > topThree[0].Count {
			topThree[0], topThree[1] = topThree[1], topThree[0]
		}
	}

	fmt.Println(topThree[0].N * topThree[1].N * topThree[2].N)
}

func check(e error) {
	if e != nil {
		panic(e)
	}
}
