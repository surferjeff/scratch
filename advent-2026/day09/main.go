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
	FillGrid(&grid)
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

type Maps struct {
	charToTrace []byte
	traceToChar []byte
}

func makeMaps() Maps {
	cmap := make([]byte, 256)
	cmap['7'] = DirDown | DirLeft
	cmap['F'] = DirDown | DirRight
	cmap['L'] = DirUp | DirRight
	cmap['J'] = DirUp | DirLeft
	cmap['-'] = DirRight | DirLeft
	cmap['|'] = DirUp | DirDown
	cmap['.'] = 0xFF
	cmap['#'] = 0

	tmap := make([]byte, 256)
	for c, dirs := range cmap {
		tmap[dirs] = byte(c)
	}
	tmap[0] = '#'
	return Maps{cmap, tmap}
}

func GridFromLines(lines []string) Grid {
	height := len(lines)
	width := len(lines[0])
	g := Grid{
		width:  width,
		height: height,
		grid:   make([]byte, width*height),
	}
	maps := makeMaps()
	j := 0
	for _, line := range lines {
		line = strings.TrimSpace(line)
		for _, c := range line {
			g.grid[j] = maps.charToTrace[c]
			j += 1
		}
	}
	return g
}

func (g Grid) get(x, y int) byte {
	if x < 0 || y < 0 || x >= g.width || y >= g.height {
		return 0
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

const (
	DirUp    = 1 << 0 // 1
	DirRight = 1 << 1 // 2
	DirDown  = 1 << 2 // 4
	DirLeft  = 1 << 3 // 8
)

func FillGrid(g *Grid) {
	var q Queue
	for x := range g.width {
		for y := range g.height {
			trace := possibleTraces(*g, x, y)
			if fillCell(g, x, y, trace) {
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

func fillCell(g *Grid, x, y int, trace byte) bool {
	if trace != 0 {
		g.set(x, y, trace)
		return true
	}
	return false
}

func possibleTraces(g Grid, x, y int) byte {
	if 0xFF != g.get(x, y) {
		return 0
	}
	var mustDirs byte
	var cannotDirs byte

	checkNeighbor := func(dir, opp byte, nx, ny int) {
		val := g.get(nx, ny)
		if val == 0 { // border or '#'
			cannotDirs |= dir
		} else if val != 0xFF { // already determined trace
			if val&opp != 0 {
				mustDirs |= dir
			} else {
				cannotDirs |= dir
			}
		}
	}

	checkNeighbor(DirUp, DirDown, x, y-1)
	checkNeighbor(DirDown, DirUp, x, y+1)
	checkNeighbor(DirLeft, DirRight, x-1, y)
	checkNeighbor(DirRight, DirLeft, x+1, y)

	var match byte
	count := 0
	checkShape := func(shape byte) {
		if (shape&mustDirs) == mustDirs && (shape&cannotDirs) == 0 {
			match = shape
			count++
		}
	}
	checkShape(DirUp | DirDown)    // |
	checkShape(DirLeft | DirRight) // -
	checkShape(DirDown | DirRight) // F
	checkShape(DirDown | DirLeft)  // 7
	checkShape(DirUp | DirRight)   // L
	checkShape(DirUp | DirLeft)    // J

	if count == 1 {
		return match
	}
	return 0
}

func printGrid(g Grid) {
	maps := makeMaps()
	line := make([]byte, g.width)
	for y := range g.height {
		start := y * g.width
		end := start + g.width
		for i, trace := range g.grid[start:end] {
			line[i] = maps.traceToChar[trace]
		}
		fmt.Println(string(line))
	}
}

func calculatePrintTime(g Grid) int {
	total := 0
	printTimes := makePrintTimes()
	for y := range g.height {
		xfactor := 0
		for x := range g.width {
			total += (y + xfactor + 1) * printTimes[g.get(x, y)]
			xfactor += 1000
		}
	}
	return total
}

func makePrintTimes() []int {
	times := make([]int, 256)
	times[DirUp|DirDown] = 2
	times[DirLeft|DirRight] = 3
	times[DirDown|DirRight] = 5
	times[DirDown|DirLeft] = 7
	times[DirUp|DirRight] = 11
	times[DirUp|DirLeft] = 13
	return times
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
