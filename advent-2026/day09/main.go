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

func fillCell(g *Grid, x, y int, traces int) bool {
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
	// Look for connections
	if connectsRight(left) {
		if connectsDown(up) {
			return traceJ
		}
		if connectsLeft(right) {
			return traceHoriz
		}
		if connectsUp(down) {
			return trace7
		}
	}
	if connectsDown(up) {
		if connectsLeft(right) {
			return traceL
		}
		if connectsUp(down) {
			return traceVert
		}
	}
	if connectsLeft(right) {
		if connectsUp(down) {
			return traceF
		}
	}
	traces := 63
	// Eliminate blocked possibilities
	if blocksRight(left) {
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
			traces := possibleTraces(*g, x, y)
			if fillCell(g, x, y, traces) {
				q.PushNeighbors(x, y)
			}
		}
	}
	for c, ok := q.PopFront(); ok; c, ok = q.PopFront() {
		traces := possibleTraces(*g, c.X, c.Y)
		if fillCell(g, c.X, c.Y, traces) {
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

// Returns 2 if grid contains more than 1 circuit.
func CountCircuits(g Grid) int {
	// Find a starting place
	var start Coord
	var hashCount int
	for x := range g.width {
		for y := range g.width {
			c := g.get(x, y)
			switch c {
			case '#':
				hashCount += 1
			case '.':
				// nothing to do
			default:
				start = Coord{x, y}
			}
		}
	}
	visited := make(map[Coord]bool)
	pos := start
	length := 0
	for ; length == 0 || pos != start; length++ {
		c := string(g.get(pos.X, pos.Y))
		leftCoord := Coord{X: pos.X - 1, Y: pos.Y}
		if connectsLeft(c) && !visited[leftCoord] {
			visited[leftCoord] = true
			pos = leftCoord
			continue
		}
		rightCoord := Coord{X: pos.X + 1, Y: pos.Y}
		if connectsRight(c) && !visited[rightCoord] {
			visited[rightCoord] = true
			pos = rightCoord
			continue
		}
		upCoord := Coord{X: pos.X, Y: pos.Y - 1}
		if connectsUp(c) && !visited[upCoord] {
			visited[upCoord] = true
			pos = upCoord
			continue
		}
		downCoord := Coord{X: pos.X, Y: pos.Y + 1}
		if connectsDown(c) && !visited[downCoord] {
			visited[downCoord] = true
			pos = downCoord
			continue
		}
		return 0
	}
	if length+hashCount == g.width*g.height {
		return 1
	} else {
		return 2
	}
}

func CompleteCircuit(g Grid) bool {
	dotCount := 0
	for _, c := range g.grid {
		if c == '.' {
			dotCount += 1
		}
	}
	i := slices.Index(g.grid, '.')
	x := i % g.width
	y := i / g.width
	return completeCircuit(g, Coord{x, y}, dotCount, x, y)
}

func completeCircuit(g Grid, start Coord, dotCount int, x, y int) bool {
	if dotCount == 0 {
		return x == start.X && y == start.Y
	}
	traces := possibleTraces(g, x, y)
	if 0 == traces {
		return false
	}
	fmt.Printf("\nx: %d\ty: %d\tdotCount: %d\n", x, y, dotCount)
	printGrid(g)
	fmt.Println()
	if traces&trace7 != 0 {
		g.set(x, y, '7')
		if completeCircuit(g, start, dotCount-1, x-1, y) || completeCircuit(g, start, dotCount-1, x, y+1) {
			return true
		}
	}
	if traces&traceF != 0 {
		g.set(x, y, 'F')
		if completeCircuit(g, start, dotCount-1, x+1, y) || completeCircuit(g, start, dotCount-1, x, y+1) {
			return true
		}
	}
	if traces&traceL != 0 {
		g.set(x, y, 'L')
		if completeCircuit(g, start, dotCount-1, x+1, y) || completeCircuit(g, start, dotCount-1, x, y-1) {
			return true
		}
	}
	if traces&traceJ != 0 {
		g.set(x, y, 'J')
		if completeCircuit(g, start, dotCount-1, x-1, y) || completeCircuit(g, start, dotCount-1, x, y-1) {
			return true
		}
	}
	if traces&traceHoriz != 0 {
		g.set(x, y, '-')
		if completeCircuit(g, start, dotCount-1, x-1, y) || completeCircuit(g, start, dotCount-1, x+1, y) {
			return true
		}
	}
	if traces&traceVert != 0 {
		g.set(x, y, '|')
		if completeCircuit(g, start, dotCount-1, x, y-1) || completeCircuit(g, start, dotCount-1, x, y+1) {
			return true
		}
	}
	g.set(x, y, '.')
	return false
}
