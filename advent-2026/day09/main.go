package main

import (
	"fmt"
	"io/fs"
	"os"
	"strings"
)

func main() {
	bytes, err := fs.ReadFile(os.DirFS("."), "input.txt")
	if nil != err {
		panic(err)
	}
	grid := GridFromText(string(bytes))
	FillGrid(&grid)
	fmt.Printf("Part 1: %v microseconds\n", calculatePrintTime(grid))

	SolvePart2(&grid)
	fmt.Printf("Part 2: %v microseconds\n", calculatePrintTime(grid))
}

type Grid struct {
	width, height int
	grid          []byte
}

func GridFromText(text string) Grid {
	return GridFromLines(strings.Split(strings.TrimSpace(text), "\n"))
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
	height, width := len(lines), len(strings.TrimSpace(lines[0]))
	g := Grid{width: width, height: height, grid: make([]byte, width*height)}
	maps := makeMaps()
	j := 0
	for _, line := range lines {
		for _, c := range strings.TrimSpace(line) {
			g.grid[j] = maps.charToTrace[c]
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

const (
	DirUp    = 1 << 0 // 1
	DirRight = 1 << 1 // 2
	DirDown  = 1 << 2 // 4
	DirLeft  = 1 << 3 // 8
)

type dirInfo struct {
	dx, dy   int
	dir, opp byte
}

var dirs = []dirInfo{
	{0, -1, DirUp, DirDown},
	{1, 0, DirRight, DirLeft},
	{0, 1, DirDown, DirUp},
	{-1, 0, DirLeft, DirRight},
}

var allShapes = []byte{
	DirUp | DirDown, DirLeft | DirRight,
	DirDown | DirRight, DirDown | DirLeft,
	DirUp | DirRight, DirUp | DirLeft,
}

func canPlace(g Grid, x, y int, s byte) bool {
	for _, d := range dirs {
		n := g.get(x+d.dx, y+d.dy)
		if s&d.dir != 0 {
			if n == 0 || (n != 0xFF && n&d.opp == 0) {
				return false
			}
		} else if n != 0xFF && n&d.opp != 0 {
			return false
		}
	}
	return true
}

func deduceTrace(g Grid, x, y int) byte {
	if g.get(x, y) != 0xFF {
		return 0
	}
	var match byte
	count := 0
	for _, s := range allShapes {
		if canPlace(g, x, y, s) {
			match = s
			count++
		}
	}
	if count == 1 {
		return match
	}
	return 0
}

func FillGrid(g *Grid) {
	for changed := true; changed; {
		changed = false
		for y := range g.height {
			for x := range g.width {
				if g.get(x, y) == 0xFF {
					if t := deduceTrace(*g, x, y); t != 0 {
						g.set(x, y, t)
						changed = true
					}
				}
			}
		}
	}
}

func formsPrematureCycle(g Grid, x, y int, s byte, totalTraces int) bool {
	var di dirInfo
	for _, d := range dirs {
		if s&d.dir != 0 {
			di = d
			break
		}
	}
	cx, cy, length := x, y, 0
	for {
		cx += di.dx
		cy += di.dy
		length++
		if cx == x && cy == y {
			return length < totalTraces
		}
		val := g.get(cx, cy)
		if val == 0 || val == 0xFF {
			return false
		}
		for _, d := range dirs {
			if d.dir == (val &^ di.opp) {
				di = d
				break
			}
		}
	}
}

func SolvePart2(g *Grid) bool {
	FillGrid(g)
	totalTraces := 0
	for _, b := range g.grid {
		if b != 0 {
			totalTraces++
		}
	}
	return solve(g, totalTraces)
}

func solve(g *Grid, totalTraces int) bool {
	// bestX, bestY: coordinates of the empty cell with the fewest valid options (MRV heuristic).
	// minChoices: fewest number of choices found so far (initialized to 7 since there are at most 6 shapes).
	bestX, bestY, minChoices := -1, -1, 7
	// bestShapes: candidate shapes that can be placed at (bestX, bestY).
	var bestShapes [6]byte
	for y := range g.height {
		for x := range g.width {
			if g.get(x, y) != 0xFF {
				continue
			}
			// shapes: valid candidate shapes for the current cell (x, y).
			// nShapes: count of valid candidate shapes found for (x, y).
			var shapes [6]byte
			nShapes := 0
			for _, s := range allShapes {
				if canPlace(*g, x, y, s) && !formsPrematureCycle(*g, x, y, s, totalTraces) {
					shapes[nShapes] = s
					nShapes++
				}
			}
			if nShapes == 0 {
				return false
			}
			if nShapes < minChoices {
				bestX, bestY, minChoices, bestShapes = x, y, nShapes, shapes
				if minChoices == 1 {
					break
				}
			}
		}
		if minChoices == 1 {
			break
		}
	}
	if bestX == -1 {
		return true
	}
	for i := range minChoices {
		g.set(bestX, bestY, bestShapes[i])
		if solve(g, totalTraces) {
			return true
		}
		g.set(bestX, bestY, 0xFF)
	}
	return false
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
