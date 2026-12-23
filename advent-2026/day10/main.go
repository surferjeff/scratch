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
	if err != nil {
		panic(err)
	}
	grids := GridsFromText(string(input))
	for _, grid := range grids {
		PrintGrid(grid)
		fmt.Println()
	}
}

type Grid struct {
	width, height int
	grid          []byte
}

func NewGrid(width, height int) Grid {
	return Grid{width, height, make([]byte, width*height)}
}

func GridsFromText(text string) []Grid {
	var grids []Grid
	lines := strings.Split(strings.TrimSpace(text), "\n")
	lines = append(lines, "")
	start := 0
	for i, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" && i > start {
			grids = append(grids, GridFromLines(lines[start:i]))
			start = i + 1
		}
	}
	return grids
}

func GridFromLines(lines []string) Grid {
	height, width := len(lines), len(strings.TrimSpace(lines[0]))
	g := Grid{width: width, height: height, grid: make([]byte, width*height)}
	j := 0
	for _, line := range lines {
		for _, c := range strings.TrimSpace(line) {
			g.grid[j] = byte(c)
			j += 1
		}
	}
	return g
}

func (g Grid) get(x, y int) byte {
	if x < 0 || y < 0 || x >= g.width || y >= g.height {
		return 0
	}
	return g.grid[g.width*y+x]
}

func (g *Grid) set(x, y int, v byte) {
	g.grid[g.width*y+x] = v
}

func PrintGrid(g Grid) {
	line := make([]byte, g.width)
	for y := range g.height {
		start := y * g.width
		end := start + g.width
		copy(line, g.grid[start:end])
		fmt.Println(string(line))
	}
}

type Coord struct {
	X, Y int
}

func FindShelters(g Grid) {
	var shelters []Coord
	for i, c := range g.grid {
		if c == 'S' {
			shelters = append(shelters, Coord{X: i % g.width, Y: i / g.width})
		}
	}
	var q Queue
	for _, shelter := range shelters {
		q.Push([]Coord{shelter})
	}

}

type Path = []Coord

type Queue struct {
	front, back []Path
}

func (q *Queue) Push(path Path) {
	q.back = append(q.back, path)
}

func (q *Queue) Pop() Path {
	if len(q.front) == 0 {
		q.front = q.back
		slices.Reverse(q.front)
		q.back = nil
	}
	if len(q.front) == 0 {
		return nil
	} else {
		newLen := len(q.front) - 1
		path := q.front[newLen]
		q.front = q.front[0:newLen]
		return path
	}
}
