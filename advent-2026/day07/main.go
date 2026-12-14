package main

import (
	"fmt"
	"io/fs"
	"os"
	"strings"
)

type Coord struct {
	X, Y int
}

func CoordFromString(s string) Coord {
	var coord Coord
	n := strings.Split(s, ",")
	fmt.Sscan(n[0], &coord.X)
	fmt.Sscan(n[1], &coord.Y)
	return coord
}

func ParseMap(lines []string) map[string]Coord {
	m := make(map[string]Coord)
	for {
		var remaining []string
		for _, line := range lines {
			words := strings.Split(line, " ")
			if len(words) < 4 {
				continue
			}
			if "at" == words[2] {
				m[words[0]] = CoordFromString(words[3])
			} else if "between" == words[2] {
				a, founda := m[words[3]]
				b, foundb := m[words[5]]
				if founda && foundb {
					m[words[0]] = Coord{
						X: (a.X + b.X) >> 1,
						Y: (a.Y + b.Y) >> 1,
					}
				} else {
					remaining = append(remaining, line)
				}
			} else {
				other, found := m[words[4]]
				if found {
					delta := CoordFromString(words[2])
					m[words[0]] = Coord{
						X: (other.X + delta.X),
						Y: (other.Y + delta.Y),
					}
				} else {
					remaining = append(remaining, line)
				}
			}
		}
		if len(lines) == len(remaining) {
			return m
		}
		lines = remaining
	}
}

func FindX(m map[string]Coord) (Coord, int) {
	var largestC Coord
	largest := 0
	mask := make(map[Coord]bool)
	for _, coord := range m {
		mask[coord] = true
	}
	for _, c := range m {
		for step := 1; true; step++ {
			nw := Coord{X: c.X - step, Y: c.Y - step}
			ne := Coord{X: c.X + step, Y: c.Y - step}
			sw := Coord{X: c.X - step, Y: c.Y + step}
			se := Coord{X: c.X + step, Y: c.Y - step}
			if mask[nw] && mask[ne] && mask[sw] && mask[se] {
				if step > largest {
					largestC = c
					largest = step
				}
			} else {
				break
			}
		}
	}
	return largestC, largest
}

func main() {
	input, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if err != nil {
		panic(err)
	}
	lines := strings.Split(string(input), "\n")
	m := ParseMap(lines)
	fmt.Printf("part1: %v\n", m["SHOVEL"])
	center, size := FindX(m)
	fmt.Printf("part2: %v: %v", center, size)
}
