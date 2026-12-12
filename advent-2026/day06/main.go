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
	edges := ParseInput(string(input))
	middle := FindMiddle(edges)
	fmt.Printf("part1: %v\n", middle)

	grid := BuildGrid(edges)
	known := make(map[int]Coord)
	known[1] = Coord{47, 30}
	known[2] = Coord{29, 59}
	known[3] = Coord{56, 35}
	flipX := grid.flipX()
	flipY := grid.flipY()
	flipXY := flipX.flipY()
	_ = grid.solves(known, 2026) || flipX.solves(known, 2026) || flipY.solves(
		known, 2026) || flipXY.solves(known, 2026)
}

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

type Middle struct {
	id    int
	depth int
}

func FindMiddle(links map[int][]int) Middle {
	genCount := 0
	gen1 := make(map[int]bool)
	visited := make(map[int]bool)
	for node, val := range links {
		switch len(val) {
		case 3: // An edge node
			gen1[node] = true
			visited[node] = true
		case 2: // A corner
			visited[node] = true
		}
	}
	gen2 := make(map[int]bool)
	for {
		genCount += 1
		for node := range gen1 {
			for _, node2 := range links[node] {
				if visited[node2] {
					continue
				}
				visited[node2] = true
				gen2[node2] = true
			}
		}
		if len(gen2) < 2 {
			for middle := range gen2 {
				return Middle{id: middle, depth: genCount}
			}
		}
		gen1 = gen2
		gen2 = make(map[int]bool)
	}
}

func BuildGrid(links map[int][]int) Grid {
	// Find a corner, call it the origin.
	var origin int
	for node, val := range links {
		if 2 == len(val) {
			origin = node
			break
		}
	}
	// Construct the top row.
	visited := make(map[int]bool)
	visited[origin] = true
	next := links[origin][0]
	visited[next] = true
	row := []int{origin, next}
	for done := false; !done; {
		for _, neighbor := range links[next] {
			if visited[neighbor] {
				continue
			}
			linkCount := len(links[neighbor])
			if 3 == linkCount {
				row = append(row, neighbor)
				visited[neighbor] = true
				next = neighbor
				break
			} else if 2 == linkCount {
				row = append(row, neighbor)
				visited[neighbor] = true
				done = true
				break
			}
		}
	}
	dim := len(row)
	grid := makeGrid(dim)
	for y := 0; y < dim; y++ {
		nextRow := make([]int, dim)
		for x, node := range row {
			grid.set(x, y, node)
			for _, neighbor := range links[node] {
				if visited[neighbor] {
					continue
				}
				visited[neighbor] = true
				nextRow[x] = neighbor
				break
			}
		}
		row = nextRow
	}
	return grid
}

type Grid struct {
	array []int
	dim   int
}

func makeGrid(dim int) Grid {
	return Grid{make([]int, dim*dim), dim}
}

func (g Grid) get(x, y int) int {
	return g.array[y*g.dim+x]
}

func (g Grid) set(x, y, val int) {
	g.array[y*g.dim+x] = val
}

func (g Grid) flipX() Grid {
	flipped := makeGrid(g.dim)
	for y := 0; y < g.dim; y++ {
		for x := 0; x < g.dim; x++ {
			flipped.set(x, y, g.get(g.dim-x-1, y))
		}
	}
	return flipped
}

func (g Grid) flipY() Grid {
	flipped := makeGrid(g.dim)
	for y := 0; y < g.dim; y++ {
		for x := 0; x < g.dim; x++ {
			flipped.set(x, y, g.get(x, g.dim-y-1))
		}
	}
	return flipped
}

func (g Grid) print() {
	for y := 0; y < g.dim; y++ {
		for x := 0; x < g.dim; x++ {
			fmt.Printf("%v\t", g.get(x, y))
		}
		fmt.Println()
	}
}

type Coord struct {
	x, y int
}

func (g Grid) solves(known map[int]Coord, needle int) bool {
	for id, coord := range known {
		if g.get(coord.x, coord.y) != id {
			return false
		}
	}
	// The grid orientation is correct.  Find the needle
	for i, n := range g.array {
		if n == needle {
			y := i / g.dim
			x := i % g.dim
			fmt.Printf("part2: %v, %v\n", x, y)
			return true
		}
	}
	return false
}
