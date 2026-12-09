package main

import (
	"fmt"
	"strings"
)

func main() {
	text := "[oct] [bksp] [6] [*9] [1->9] [/3] [*7] [0->9] [3]"
	buttons := parseButtonList(text)
	fmt.Printf("buttons: %v", buttons)
	sum := EnumeratePresses(buttons)
	fmt.Printf("part1: %v\n", sum)
	sum2 := EnumeratePresses2(buttons)
	fmt.Printf("part2: %v\n", sum2)
}

const (
	Octal = iota
	Backspace
	Append
	Multiply
	Replace
	Divide
)

type Button struct {
	Kind int
	A    int
	B    int
}

type ParseState struct {
	text []byte
	i    int
}

func (ps *ParseState) IsDone() bool {
	return ps.i >= len(ps.text)
}

func (ps *ParseState) SkipWhiteSpace() {
	for ; ps.i < len(ps.text); ps.i += 1 {
		c := ps.text[ps.i]
		if c != ' ' && c != '\t' && c != '\r' && c != '\n' {
			break
		}
	}
}

func (ps *ParseState) Print() {
	fmt.Printf("%v\n", string(ps.text))
	for i := 0; i < ps.i; i++ {
		fmt.Print(" ")
	}
	fmt.Println("^")
}

func parseButton(ps *ParseState) Button {
	ps.Print()
	ps.i += 1 // pass [
	c := ps.text[ps.i]
	if c >= '0' && c <= '9' {
		n := parseNumber(ps)
		d := ps.text[ps.i]
		switch d {
		case ']':
			ps.i += 1
			return Button{Kind: Append, A: n}
		case '-':
			ps.i += 2
			m := parseNumber(ps)
			ps.i += 1
			return Button{Kind: Replace, A: n, B: m}
		}
	}
	switch c {
	case 'o':
		ps.i += 4
		return Button{Kind: Octal}
	case 'b':
		ps.i += 5
		return Button{Kind: Backspace}
	case '*':
		ps.i += 1
		n := parseNumber(ps)
		ps.i += 1
		return Button{Kind: Multiply, A: n}
	case '/':
		ps.i += 1
		n := parseNumber(ps)
		ps.i += 1
		return Button{Kind: Divide, A: n}
	}
	panic("Not a button")
}

func parseNumber(ps *ParseState) int {
	n := 0
	for {
		c := ps.text[ps.i]
		if c >= '0' && c <= '9' {
			n = n*10 + (int(c) - '0')
			ps.i += 1
		} else {
			return n
		}
	}
}

func parseButtonList(text string) []Button {
	ps := ParseState{text: []byte(text), i: 0}
	var buttons []Button
	for ps.SkipWhiteSpace(); !ps.IsDone(); ps.SkipWhiteSpace() {
		buttons = append(buttons, parseButton(&ps))
	}
	return buttons
}

type Microwave struct {
	n int
}

func (m *Microwave) Press(button Button) {
	switch button.Kind {
	case Multiply:
		m.n *= button.A
	case Divide:
		m.n /= button.A
	case Append:
		if m.n == 0 {
			m.n = button.A
		} else {
			a := fmt.Sprint(button.A)
			n := fmt.Sprint(m.n)
			fmt.Sscan(n+a, &m.n)
		}
	case Backspace:
		m.n = m.n / 10
	case Replace:
		digits := fmt.Sprint(m.n)
		text := strings.Replace(digits, fmt.Sprint(button.A), fmt.Sprint(button.B), -1)
		fmt.Sscan(text, &m.n)
	case Octal:
		text := fmt.Sprintf("%o", m.n)
		fmt.Sscan(text, &m.n)
	}
}

func EnumeratePresses(buttons []Button) int {
	presses := make(map[int]bool)
	var m Microwave
	enumeratePresses(m, buttons, 3, presses)
	sum := 0
	for key := range presses {
		sum += key
	}
	return sum
}

func enumeratePresses(m Microwave, buttons []Button, count int, presses map[int]bool) {
	if count < 0 {
		return
	}
	for _, button := range buttons {
		m2 := m
		m2.Press(button)
		presses[m.n] = true
		enumeratePresses(m2, buttons, count-1, presses)
	}
}

func EnumeratePresses2(buttons []Button) int {
	presses := make(map[int]bool)
	var m Microwave
	enumeratePresses2(m, buttons, presses)
	sum := 0
	for key := range presses {
		sum += key
	}
	return sum
}

func enumeratePresses2(m Microwave, buttons []Button, presses map[int]bool) {
	for _, button := range buttons {
		m2 := m
		m2.Press(button)
		if m2.n > 9999 {
			continue
		}
		if presses[m2.n] {
			continue
		}
		presses[m2.n] = true
		enumeratePresses2(m2, buttons, presses)
	}
}
