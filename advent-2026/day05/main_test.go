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

func TestMicrowave(t *testing.T) {
	var m Microwave
	button := Button{Kind: Replace, A: 0, B: 3}
	m.Press(button)
	if m.n != 3 {
		t.Fatal("Expected 3")
	}
	m.Press(Button{Kind: Multiply, A: 4})
	if m.n != 12 {
		t.Fatal("Expected 12")
	}
	m.Press(Button{Kind: Divide, A: 2})
	if m.n != 6 {
		t.Fatal("Expected 6")
	}
	m.Press(Button{Kind: Append, A: 123})
	if m.n != 6123 {
		t.Fatalf("Expected 6123, got %v", m.n)
	}
	m.Press(Button{Kind: Octal})
	if m.n != 13753 {
		t.Fatalf("Expected 13753, got %v", m.n)
	}
	m.Press(Button{Kind: Backspace})
	if m.n != 1375 {
		t.Fatalf("Expected 1375, got %v", m.n)
	}
}

func TestExample(t *testing.T) {
	buttons := "[9] [*9] [/2] [1->9] [oct] [bksp]"
	buttonList := parseButtonList(buttons)
	sum := EnumeratePresses(buttonList)
	if sum != 4268 {
		t.Fatalf("Expected 4268, got %v", sum)
	}
}
