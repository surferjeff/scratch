package main

import (
	"fmt"
	"math"
)

func getChar(seed string, idx int64) byte {
	seedLen := int64(len(seed))
	if idx < seedLen {
		return seed[idx]
	}

	d := idx - seedLen
	n := int64((1 + math.Sqrt(float64(1+8*d))) / 2)
	for (n-1)*n/2 > d {
		n--
	}
	for n*(n+1)/2 <= d {
		n++
	}

	startOfStep := seedLen + (n-1)*n/2
	k := idx - startOfStep
	prevIdx := (2*n - 2) - k
	return getChar(seed, prevIdx)
}

func getPassword(seed string, start int64, length int) string {
	res := make([]byte, length)
	for i := 0; i < length; i++ {
		res[i] = getChar(seed, start-1+int64(i))
	}
	return string(res)
}

func extendPass(seed string, start, length int) string {
	return getPassword(seed, int64(start), length)
}

func main() {
	seed := "kjfvqbtp"
	start := int64(1506)
	length := 16

	fmt.Printf("part1: %v\n", getPassword(seed, start, length))
	fmt.Printf("part2: %v\n", getPassword(seed, start+100000000000000, length))
}
