package main

import "fmt"

func extendPass(seed string, start, length int) string {
	pass := []byte(seed)
	for i := 0; len(pass) < start+length; i++ {
		for j := i + i; j >= i; j-- {
			pass = append(pass, pass[j])
		}
		fmt.Printf("Step %v:\t%v\n", i+1, string(pass))
	}
	return string(pass[start-1 : start-1+length])
}

func main() {
	pass := extendPass("kjfvqbtp", 1506, 16)
	fmt.Printf("part1: %v\n", pass)
}
