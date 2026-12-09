package main

import (
	"fmt"
	"io/fs"
	"os"
	"strings"
)

func main() {
	input, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if err != nil {
		panic(err)
	}
	text := strings.TrimSpace(string(input))
	lines := strings.Split(text, "\n")
	CountMatches(lines)
	joined := strings.Join(lines, "")
	var joinedLines []string
	joinedLines = append(joinedLines, joined)
	CountMatches(joinedLines)
}

func CountMatches(lines []string) int {
	sum := 0
	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		mm := MinMatch(line)
		fmt.Printf("%v\t%v\n", mm, line)
		sum += mm
	}
	fmt.Printf("Final Sum: %v\n", sum)
	return sum
}

func MinMatch(barcode string) int {
	for i := 1; i < len(barcode); i++ {
		if CanWrap([]byte(barcode), i) {
			return i
		}
	}
	return len(barcode)
}

func CanWrap(barcode []byte, length int) bool {
	i := 0
	for j := length; j < len(barcode); j++ {
		a, b := barcode[i], barcode[j]
		if a == b || b == '?' {
			// Ok.
		} else if a == '?' {
			barcode[i] = b
		} else {
			return false
		}
		if i+1 == length {
			i = 0
		} else {
			i += 1
		}
	}
	return true
}
