package main

import (
	"fmt"
	"io/fs"
	"os"
	"strings"
)

func main() {
	input, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if nil != err {
		panic(err)
	}
	n := EvalText(string(input), 2026)
	fmt.Printf("part 1: %d\n", n)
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
