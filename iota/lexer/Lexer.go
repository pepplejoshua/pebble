package lexer

type DiagnosticCode uint8

const (
	InvalidToken DiagnosticCode = iota
	UnterminatedString
	UnterminatedCharacter
	UnknownCharacterEscape
)

type Diagnostic struct {
	Start int
	End   int
	Code  DiagnosticCode
}

type State struct {
	Tokens     []Token
	Diagnostic []Diagnostic
	src        []byte
}

func (s *State) lastToken() *Token {
	if len(s.Tokens) == 0 {
		return nil
	}
	return &s.Tokens[len(s.Tokens)-1]
}

func canTerminate(token Token) bool {
	switch token.Kind {
	case Name,
		Break,
		Continue,
		Return,
		Int,
		Float,
		String,
		Char,
		RParen,
		RBrace,
		RBracket,
		OptionalUnwrap,
		ResultUnwrap,
		True,
		False:
		return true
	default:
		return false
	}
}

func (s *State) skipWs() {
	// \n is a line ending
	// \r is a carriage return
	// \r\n is also a line ending
}

func (s *State) skipComment() {

}

func (s *State) lexNumber() Token

func (s *State) lexString() Token

func (s *State) lexChar() Token

func (s *State) lexName() Token

func (s *State) lexOperator() Token

func Lex(source []byte) *State {
	s := &State{
		Tokens:     make([]Token, 0),
		Diagnostic: make([]Diagnostic, 0),
		src:        source,
	}

	return s
}
