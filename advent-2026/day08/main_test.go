package main

import (
	"fmt"
	"testing"
)

func TestSample(t *testing.T) {
	pass := extendPass("abcde", 60, 8)
	expected := "dceacbed"
	if pass != expected {
		fmt.Printf("Expected %v, got %v\n", expected, pass)
		t.Fail()
	}
}

func TestSamplePart2(t *testing.T) {
	pass := getPassword("abcde", 100000000000060, 8)
	expected := "edebcaac"
	if pass != expected {
		fmt.Printf("Expected %v, got %v\n", expected, pass)
		t.Fail()
	}
}
