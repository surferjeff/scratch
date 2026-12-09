package main

import "fmt"

func main() {
	text := "[oct] [bksp] [6] [*9] [1->9] [/3] [*7] [0->9] [3]"
	buttons := parseButtonList(text)
	fmt.Printf("buttons: %v", buttons)
}

const (
	octal = iota
	backspace
	number
	multiply
	replace
	divide
)

type Button struct {
	kind int
	a    int
	b    int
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
			return Button{kind: number, a: n}
		case '-':
			ps.i += 2
			m := parseNumber(ps)
			ps.i += 1
			return Button{kind: replace, a: n, b: m}
		}
	}
	switch c {
	case 'o':
		ps.i += 4
		return Button{kind: octal}
	case 'b':
		ps.i += 5
		return Button{kind: backspace}
	case '*':
		ps.i += 1
		n := parseNumber(ps)
		ps.i += 1
		return Button{kind: multiply, a: n}
	case '/':
		ps.i += 1
		n := parseNumber(ps)
		ps.i += 1
		return Button{kind: divide, a: n}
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
