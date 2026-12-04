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
	state := lexer.Lex(src)

	for _, token := range state.Tokens {
		fmt.Printf("%s\n", token.ToString(state))
	}
}
