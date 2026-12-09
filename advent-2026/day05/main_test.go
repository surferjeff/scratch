package main

import (
	"fmt"
	"testing"
)

func TestParseButtonList(t *testing.T) {
	text := "[oct] [bksp] [6] [*9] [1->9] [/3] [*7] [0->9] [3]"
	buttons := parseButtonList(text)
	fmt.Printf("buttons: %v", buttons)
}
