package main

import (
	"fmt"
	"testing"
)

func test(expected int, barcode string) {
	got := MinMatch(barcode)
	if got != expected {
		panic(fmt.Sprintf("%v != %v for %v.", expected, got, barcode))
	}
}

func TestQQ(t *testing.T) {
	test(1, "??")
}
