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
	part2Ans := SolvePart2(string(input), 2026)
	fmt.Printf("part 2: %d\n", len(part2Ans))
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

func SolvePart2(text string, acc int) []int {
	text = strings.TrimSpace(text)
	lines := strings.Split(text, "\n")
	slices.Reverse(lines)
	solutions := []int{acc}
	for _, line := range lines {
		solutions = Eval2(line, solutions)
	}
	slices.Sort(solutions)
	return solutions
}

func Eval2(line string, solutions []int) []int {
	line = strings.TrimSpace(line)
	if line == "" {
		return solutions
	}
	words := strings.Split(line, " ")

	hasCond := len(words) > 5
	var condOp string
	var condVal int
	if len(words) > 5 {
		condOp = words[7]
		fmt.Sscan(words[8], &condVal)
	}

	var next []int
	for _, out := range solutions {
		// Case 1: The instruction was skipped (only possible if conditional).
		if hasCond {
			if condOp == "<" && out >= condVal {
				next = append(next, out)
			} else if condOp == ">" && out <= condVal {
				next = append(next, out)
			}
		}

		// Case 2: The instruction executed.
		var in int
		if words[2] == "acc" {
			var x int
			fmt.Sscan(words[4], &x)
			in = out - x
		} else {
			var x int
			fmt.Sscan(words[2], &x)
			in = x - out
		}

		// Validate against condition (if conditional)
		if !hasCond || (condOp == "<" && in < condVal) || (condOp == ">" && in > condVal) {
			next = append(next, in)
		}
	}

	return next
}
