package main

import "fmt"

func extendPass(seed string, start, length int) string {
	pass := []byte(seed)
	for i := 0; len(pass) < start+length; i++ {
		for j := i + i + 2; j-1 > i; j-- {
			pass = append(pass, pass[j-1])
		}
	}
	return string(pass[start : start+length])
}

func main() {
	pass := extendPass("kjfvqbtp", 1506, 16)
	fmt.Printf("part1: %v\n", pass)
}
