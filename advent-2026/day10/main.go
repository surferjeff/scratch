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
	oob           byte
}

func NewGrid(width, height int, oob byte) Grid {
	return Grid{width, height, make([]byte, width*height), oob}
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
		return g.oob
	}
	return g.grid[g.width*y+x]
}

func (g *Grid) set(x, y int, v byte) {
	g.grid[g.width*y+x] = v
}

func PrintGrid(g Grid) {
	for y := range g.height {
		start := y * g.width
		end := start + g.width
		fmt.Println(string(g.grid[start:end]))
	}
}

type Coord struct {
	X, Y int
}

var directions = []Coord{
	{1, 0},
	{-1, 0},
	{0, 1},
	{0, -1},
}

func SolvePart1(text string) int {
	grids := GridsFromText(text)
	product := 1
	for _, grid := range grids {
		product *= SolveOne(grid)
	}
	return product
}

func SolveOne(g Grid) int {
	var shelters []Coord
	for i, c := range g.grid {
		if c == 'S' {
			shelters = append(shelters, Coord{X: i % g.width, Y: i / g.width})
		}
	}
	sum := 0
	for len(shelters) > 0 {
		PrintGrid(g)
		fmt.Println()
		shelter, robot, length := FindNearestRobot(g, shelters)
		sum += length
		g.set(shelter.X, shelter.Y, '.')
		g.set(robot.X, robot.Y, '.')
		i := slices.Index(shelters, shelter)
		shelters = slices.Delete(shelters, i, i+1)
	}
	return sum
}

// Returns the shelter coordinate, robot coordinate, and length of path.
func FindNearestRobot(g Grid, shelters []Coord) (Coord, Coord, int) {
	// Now find the path from a shelter to the nearest robot.
	var q Queue
	visited := NewGrid(g.width, g.height, 1)
	for _, shelter := range shelters {
		path := Path{shelter: shelter, head: shelter, length: 1}
		q.Push(path)
		visited.set(shelter.X, shelter.Y, 1)
	}
	// Breadth-first search from all the shelters at once.
	for path := q.Pop(); path.length > 0; path = q.Pop() {
		head := path.head
		for _, dir := range directions {
			n := Coord{X: head.X + dir.X, Y: head.Y + dir.Y}
			if visited.get(n.X, n.Y) > 0 {
				continue
			}
			visited.set(n.X, n.Y, 1)
			c := g.get(n.X, n.Y)
			switch c {
			case '@':
				// Found a robot at n.
				return path.shelter, n, path.length
			case '.':
				q.Push(Path{
					head:    n,
					length:  path.length + 1,
					shelter: path.shelter,
				})
				// g.set(n.X, n.Y, '*')
				// PrintGrid(g)
				// fmt.Println()
				// _ = 2
			}
		}
	}
	panic("No path found")
}

type Path struct {
	shelter, head Coord
	length        int
}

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
		var zero Path
		return zero
	} else {
		newLen := len(q.front) - 1
		path := q.front[newLen]
		q.front = q.front[0:newLen]
		return path
	}
}
