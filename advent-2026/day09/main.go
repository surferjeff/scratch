package main

import (
	"fmt"
	"io/fs"
	"os"
	"slices"
	"strings"
)

func main() {
	bytes, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if nil != err {
		panic(err)
	}
	text := string(bytes)
	grid := GridFromText(text)
	fillGrid(&grid)
	fmt.Printf("Print time: %v micoseconds\n\n", calculatePrintTime(grid))
}

type Grid struct {
	width, height int
	grid          []byte
}

func GridFromText(text string) Grid {
	text = strings.TrimSpace(text)
	lines := strings.Split(text, "\n")
	return GridFromLines(lines)
}

func GridFromLines(lines []string) Grid {
	height := len(lines)
	width := len(lines[0])
	g := Grid{
		width:  width,
		height: height,
		grid:   make([]byte, width*height),
	}
	for i, line := range lines {
		line = strings.TrimSpace(line)
		copy(g.grid[i*width:], line)
	}
	return g
}

func (g Grid) get(x, y int) byte {
	if x < 0 || y < 0 || x >= g.width || y >= g.height {
		return '#'
	} else {
		return g.grid[g.width*y+x]
	}
}

func (g *Grid) set(x, y int, v byte) bool {
	if x < 0 || y < 0 || x >= g.width || y >= g.height {
		panic("index out of bounds")
	} else {
		g.grid[g.width*y+x] = v
	}
	return true
}

func (g Grid) Clone() Grid {
	grid := make([]byte, g.width*g.height)
	copy(grid, g.grid)
	g.grid = grid
	return g
}

func connectsLeft(c string) bool {
	return strings.Contains("7J-", c)
}

func blocksLeft(c string) bool {
	return strings.Contains("FL|#", c)
}

func connectsRight(c string) bool {
	return strings.Contains("FL-", c)
}

func blocksRight(c string) bool {
	return strings.Contains("7J|#", c)
}

func connectsUp(c string) bool {
	return strings.Contains("JL|", c)
}

func blocksUp(c string) bool {
	return strings.Contains("F7-#", c)
}

func connectsDown(c string) bool {
	return strings.Contains("F7|", c)
}

func blocksDown(c string) bool {
	return strings.Contains("JL-#", c)
}

func fillCell(g *Grid, x, y int) bool {
	clone := g.Clone()
	f1 := fillCell1(g, x, y)
	cell := g.get(x, y)
	fillCell2(&clone, x, y)
	cell2 := clone.get(x, y)
	if cell != cell2 {
		printGrid(*g)
		panic(fmt.Sprintf("Expected %c at %v, %v, found %c\n", cell, x, y, cell2))
	}
	return f1
}

func fillCell1(g *Grid, x, y int) bool {
	c := g.get(x, y)
	if c != '.' {
		return false
	}
	left := string(g.get(x-1, y))
	right := string(g.get(x+1, y))
	up := string(g.get(x, y-1))
	down := string(g.get(x, y+1))
	// Check connecting
	if connectsRight(left) {
		if connectsDown(up) {
			return g.set(x, y, 'J')
		}
		if connectsLeft(right) {
			return g.set(x, y, '-')
		}
		if connectsUp(down) {
			return g.set(x, y, '7')
		}
	}
	if connectsDown(up) {
		if connectsLeft(right) {
			return g.set(x, y, 'L')
		}
		if connectsUp(down) {
			return g.set(x, y, '|')
		}
	}
	if connectsLeft(right) {
		if connectsUp(down) {
			return g.set(x, y, 'F')
		}
	}
	// Check blocking
	if blocksRight(left) {
		if blocksDown(up) {
			return g.set(x, y, 'F')
		}
		if blocksLeft(right) {
			return g.set(x, y, '|')
		}
		if blocksUp(down) {
			return g.set(x, y, 'L')
		}
	}
	if blocksDown(up) {
		if blocksLeft(right) {
			return g.set(x, y, '7')
		}
		if blocksUp(down) {
			return g.set(x, y, '-')
		}
	}
	if blocksLeft(right) {
		if blocksUp(down) {
			return g.set(x, y, 'J')
		}
	}
	return false
}

func fillCell2(g *Grid, x, y int) bool {
	traces := possibleTraces(*g, x, y)
	switch traces {
	case traceJ:
		g.set(x, y, 'J')
		return true
	case traceL:
		g.set(x, y, 'L')
		return true
	case trace7:
		g.set(x, y, '7')
		return true
	case traceF:
		g.set(x, y, 'F')
		return true
	case traceHoriz:
		g.set(x, y, '-')
		return true
	case traceVert:
		g.set(x, y, '|')
		return true
	}
	return false
}

const (
	traceJ     = 1
	traceL     = 2
	traceF     = 4
	trace7     = 8
	traceHoriz = 16
	traceVert  = 32
)

func possibleTraces(g Grid, x, y int) int {
	c := g.get(x, y)
	if c != '.' {
		return 0
	}
	left := string(g.get(x-1, y))
	right := string(g.get(x+1, y))
	up := string(g.get(x, y-1))
	down := string(g.get(x, y+1))
	traces := 0
	if connectsRight(left) || left == "." {
		traces |= traceHoriz | traceJ | trace7
	}
	if connectsDown(up) || up == "." {
		traces |= traceVert | traceJ | traceL
	}
	if connectsLeft(right) || right == "." {
		traces |= traceHoriz | traceF | traceL
	}
	if connectsUp(down) || down == "." {
		traces |= traceVert | traceF | trace7
	}
	if blocksRight(left) || left == "." {
		traces &= ^(traceJ | trace7 | traceHoriz)
	}
	if blocksDown(up) {
		traces &= ^(traceL | traceJ | traceVert)
	}
	if blocksLeft(right) {
		traces &= ^(traceF | traceL | traceHoriz)
	}
	if blocksUp(down) {
		traces &= ^(traceF | trace7 | traceVert)
	}
	return traces
}

func fillGrid(g *Grid) {
	var q Queue
	for x := range g.width {
		for y := range g.height {
			if fillCell(g, x, y) {
				q.PushNeighbors(x, y)
			}
		}
	}
	for c, ok := q.PopFront(); ok; c, ok = q.PopFront() {
		if fillCell(g, c.X, c.Y) {
			q.PushNeighbors(c.X, c.Y)
		}
	}
}

func printGrid(g Grid) {
	for y := range g.height {
		start := y * g.width
		end := start + g.width
		fmt.Println(string(g.grid[start:end]))
	}
}

func calculatePrintTime(g Grid) int {
	total := 0
	for y := range g.height {
		xfactor := 0
		for x := range g.width {
			total += (y + xfactor + 1) * printTime(g.get(x, y))
			xfactor += 1000
		}
	}
	return total
}

func printTime(c byte) int {
	switch c {
	case '|':
		return 2
	case '-':
		return 3
	case 'F':
		return 5
	case '7':
		return 7
	case 'L':
		return 11
	case 'J':
		return 13
	}
	return 0
}

type Coord struct {
	X, Y int
}

type Queue struct {
	front []Coord
	back  []Coord
}

func (q *Queue) PushBack(x, y int) {
	q.back = append(q.back, Coord{x, y})
}

func (q *Queue) PopFront() (Coord, bool) {
	if len(q.front) == 0 {
		slices.Reverse(q.back)
		q.front = q.back
		q.back = nil
	}
	frontLen := len(q.front)
	if frontLen > 0 {
		frontLen -= 1
		c := q.front[frontLen]
		q.front = q.front[0:frontLen]
		return c, true
	} else {
		var c Coord
		return c, false
	}
}

func (q *Queue) PushNeighbors(x, y int) {
	q.PushBack(x+1, y)
	q.PushBack(x-1, y)
	q.PushBack(x, y+1)
	q.PushBack(x, y-1)
}
