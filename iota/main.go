package main

import (
	"fmt"

	"github.com/pepplejoshua/pebble/iota/lexer"
)

func main() {
	src := []byte(
		`
			a +
			b
		`,
	)
	s := &lexer.State{
		Tokens:     []lexer.Token{},
		Diagnostic: []lexer.Diagnostic{},
	}
	lexer.Lex(s, src)

	for _, token := range s.Tokens {
		fmt.Printf("%s\n", token.ToString(s))
	}
}
