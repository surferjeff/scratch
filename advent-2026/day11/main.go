package main

import (
	"fmt"
	"io/fs"
	"os"
	"slices"
	"strings"
)

func main() {
	input, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if nil != err {
		panic(err)
	}
	n := EvalText(string(input), 2026)
	fmt.Printf("part 1: %d\n", n)
	part2Count := SolvePart2(string(input), 2026)
	fmt.Printf("part 2: %d\n", part2Count)
}

func Eval(line string, acc int) int {
	line = strings.TrimSpace(line)
	words := strings.Split(line, " ")
	if len(words) > 5 {
		// Evaluate the condition
		var x int
		fmt.Sscan(words[8], &x)
		if "<" == words[7] && acc >= x {
			return acc
		}
		if ">" == words[7] && acc <= x {
			return acc
		}
	}
	if words[2] == "acc" {
		// 0   1 2   3 4  5  6   7 8
		// acc = acc + 48 if acc < 460
		var x int
		fmt.Sscan(words[4], &x)
		return acc + x
	}
	// 0   1 2    3 4   5  6  7  8
	// acc = 2109 - acc if acc > 1055
	var x int
	fmt.Sscan(words[2], &x)
	return x - acc
}

func EvalText(text string, acc int) int {
	text = strings.TrimSpace(text)
	lines := strings.Split(text, "\n")
	for _, line := range lines {
		acc = Eval(line, acc)
	}
	return acc
}

type interval struct {
	min, max int
}

func intersect(a, b interval) (interval, bool) {
	low := max(a.min, b.min)
	high := min(a.max, b.max)
	if low <= high {
		return interval{low, high}, true
	}
	return interval{}, false
}

func mergeIntervals(intervals []interval) []interval {
	if len(intervals) <= 1 {
		return intervals
	}
	slices.SortFunc(intervals, func(a, b interval) int {
		if a.min != b.min {
			return a.min - b.min
		}
		return a.max - b.max
	})
	merged := []interval{intervals[0]}
	for _, iv := range intervals[1:] {
		last := &merged[len(merged)-1]
		if iv.min <= last.max+1 {
			if iv.max > last.max {
				last.max = iv.max
			}
		} else {
			merged = append(merged, iv)
		}
	}
	return merged
}

func SolvePart2(text string, target int) int {
	text = strings.TrimSpace(text)
	lines := strings.Split(text, "\n")
	slices.Reverse(lines)

	intervals := []interval{{target, target}}
	const inf = 1 << 62

	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		words := strings.Split(line, " ")
		hasCond := len(words) > 5

		var condTrue, condFalse interval
		if hasCond {
			var condVal int
			fmt.Sscan(words[8], &condVal)
			if words[7] == "<" {
				condTrue = interval{-inf, condVal - 1}
				condFalse = interval{condVal, inf}
			} else {
				condTrue = interval{condVal + 1, inf}
				condFalse = interval{-inf, condVal}
			}
		}

		var nextIntervals []interval
		for _, iv := range intervals {
			// Branch 1: Condition was false (instruction was skipped, acc unchanged)
			if hasCond {
				if overlap, ok := intersect(iv, condFalse); ok {
					nextIntervals = append(nextIntervals, overlap)
				}
			}

			// Branch 2: Condition was true (instruction executed)
			var inInterval interval
			if words[2] == "acc" {
				var x int
				fmt.Sscan(words[4], &x)
				// out = in + x => in = out - x
				inInterval = interval{iv.min - x, iv.max - x}
			} else {
				var x int
				fmt.Sscan(words[2], &x)
				// out = x - in => in = x - out
				inInterval = interval{x - iv.max, x - iv.min}
			}

			if hasCond {
				if overlap, ok := intersect(inInterval, condTrue); ok {
					nextIntervals = append(nextIntervals, overlap)
				}
			} else {
				nextIntervals = append(nextIntervals, inInterval)
			}
		}

		intervals = mergeIntervals(nextIntervals)
	}

	total := 0
	for _, iv := range intervals {
		total += iv.max - iv.min + 1
	}
	return total
}
