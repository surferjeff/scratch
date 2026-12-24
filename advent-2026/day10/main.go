package main

import (
	"container/heap"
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
	solution := SolvePart1(string(input))
	fmt.Printf("part 1: %d\n", solution)
	solution = SolvePart2(string(input))
	fmt.Printf("part 2: %d\n", solution)
}

type Grid struct {
	width, height int
	grid          []byte
	outOfBounds   byte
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
		return g.outOfBounds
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
	var q Queue[Path]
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
			neighbor := Coord{X: head.X + dir.X, Y: head.Y + dir.Y}
			if visited.get(neighbor.X, neighbor.Y) > 0 {
				continue
			}
			visited.set(neighbor.X, neighbor.Y, 1)
			c := g.get(neighbor.X, neighbor.Y)
			switch c {
			case '@':
				// Found a robot at n.
				return path.shelter, neighbor, path.length
			case '.':
				q.Push(Path{
					head:    neighbor,
					length:  path.length + 1,
					shelter: path.shelter,
				})
			}
		}
	}
	panic("No path found")
}

type Path struct {
	shelter, head Coord
	length        int
}

type Queue[T any] struct {
	front, back []T
}

func (q *Queue[T]) Push(path T) {
	q.back = append(q.back, path)
}

func (q *Queue[T]) Empty() bool {
	return len(q.front) == 0 && len(q.back) == 0
}

func (q *Queue[T]) Pop() T {
	if len(q.front) == 0 {
		q.front = q.back
		slices.Reverse(q.front)
		q.back = nil
	}
	if len(q.front) == 0 {
		var zero T
		return zero
	} else {
		newLen := len(q.front) - 1
		path := q.front[newLen]
		q.front = q.front[0:newLen]
		return path
	}
}

type PQItem struct {
	robots   []Coord
	key      string
	steps    int
	h        int
	priority int
}

type PriorityQueue []*PQItem

func (pq PriorityQueue) Len() int { return len(pq) }
func (pq PriorityQueue) Less(i, j int) bool {
	if pq[i].priority == pq[j].priority {
		return pq[i].h < pq[j].h
	}
	return pq[i].priority < pq[j].priority
}
func (pq PriorityQueue) Swap(i, j int) { pq[i], pq[j] = pq[j], pq[i] }

func (pq *PriorityQueue) Push(x any) { *pq = append(*pq, x.(*PQItem)) }
func (pq *PriorityQueue) Pop() any {
	old := *pq
	n := len(old)
	item := old[n-1]
	old[n-1] = nil
	*pq = old[0 : n-1]
	return item
}

func SolveGrid2(g Grid) int {
	var shelters, robots []Coord
	for i, c := range g.grid {
		switch c {
		case 'S':
			shelters = append(shelters, Coord{X: i % g.width, Y: i / g.width})
		case '@':
			robots = append(robots, Coord{X: i % g.width, Y: i / g.width})
			g.grid[i] = '.'
		}
	}

	dist := make([]int, g.width*g.height)
	for i := range dist {
		dist[i] = -1
	}
	var dq Queue[Coord]
	for _, s := range shelters {
		dist[s.Y*g.width+s.X] = 0
		dq.Push(s)
	}
	for !dq.Empty() {
		curr := dq.Pop()
		d := dist[curr.Y*g.width+curr.X]
		for _, dir := range directions {
			neighbor := Coord{X: curr.X + dir.X, Y: curr.Y + dir.Y}
			if neighbor.X < 0 || neighbor.X >= g.width || neighbor.Y < 0 || neighbor.Y >= g.height {
				continue
			}
			if dist[neighbor.Y*g.width+neighbor.X] != -1 {
				continue
			}
			c := g.get(neighbor.X, neighbor.Y)
			if c == '.' || c == 'S' {
				dist[neighbor.Y*g.width+neighbor.X] = d + 1
				dq.Push(neighbor)
			}
		}
	}

	getH := func(robs []Coord) int {
		maxD := 0
		for _, r := range robs {
			d := dist[r.Y*g.width+r.X]
			if d > maxD {
				maxD = d
			}
		}
		return maxD
	}

	keyFor := func(robots []Coord) string {
		var builder strings.Builder
		sorted := make([]Coord, len(robots))
		copy(sorted, robots)
		slices.SortFunc(sorted, func(a, b Coord) int {
			if a.X != b.X {
				return a.X - b.X
			}
			return a.Y - b.Y
		})
		for _, robot := range sorted {
			fmt.Fprintf(&builder, "%d,%d ", robot.X, robot.Y)
		}
		return builder.String()
	}
	seen := make(map[string]bool)
	sheltersKey := keyFor(shelters)
	startKey := keyFor(robots)
	if startKey == sheltersKey {
		return 0
	}

	pq := &PriorityQueue{}
	heap.Init(pq)
	startH := getH(robots)
	heap.Push(pq, &PQItem{
		robots:   robots,
		key:      startKey,
		steps:    0,
		h:        startH,
		priority: startH,
	})

	for pq.Len() > 0 {
		curr := heap.Pop(pq).(*PQItem)
		if curr.key == sheltersKey {
			return curr.steps
		}
		if seen[curr.key] {
			continue
		}
		seen[curr.key] = true

		for _, dir := range directions {
			nextRobots := make([]Coord, len(curr.robots))
			for i, robot := range curr.robots {
				dirbot := Coord{robot.X + dir.X, robot.Y + dir.Y}
				c := g.get(dirbot.X, dirbot.Y)
				if c == '.' || c == 'S' {
					nextRobots[i] = dirbot
				} else {
					nextRobots[i] = robot
				}
			}
			nextKey := keyFor(nextRobots)
			if seen[nextKey] {
				continue
			}
			nextSteps := curr.steps + 1
			nextH := getH(nextRobots)
			heap.Push(pq, &PQItem{
				robots:   nextRobots,
				key:      nextKey,
				steps:    nextSteps,
				h:        nextH,
				priority: nextSteps + nextH,
			})
		}
	}
	panic("No path found.")
}

func SolvePart2(text string) int {
	grids := GridsFromText(text)
	product := 1
	for _, grid := range grids {
		product *= SolveGrid2(grid)
	}
	return product
}
