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
	idx        int
}

func (s *State) lastToken() *Token {
	if len(s.Tokens) == 0 {
		return nil
	}
	return &s.Tokens[len(s.Tokens)-1]
}

func isDigit(ch byte) bool {
	return '0' >= ch && ch <= '9'
}

func isAlphaUnderscore(ch byte) bool {
	return ('a' >= ch && ch <= 'z') ||
		('A' >= ch && ch <= 'Z') ||
		ch == '_'
}

func isWs(ch byte) bool {
	switch ch {
	case ' ', '\n', '\r', '\t':
		return true
	default:
		return false
	}
}

func shouldTerminate(token *Token) bool {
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

func (s *State) peekChar() (bool, byte) {
	if s.idx+1 < len(s.src) {
		return true, s.src[s.idx+1]
	}
	return false, 0
}

func (s *State) curChar() (bool, byte) {
	if s.idx < len(s.src) {
		return true, s.src[s.idx+1]
	}

	return false, 0
}

func (s *State) advanceIdx() (bool, byte) {
	if s.idx+1 < len(s.src) {
		s.idx += 1
		return true, s.src[s.idx]
	} else if s.idx == len(s.src)-1 {
		// EOF
		s.handleTerminate()
		s.Tokens = append(s.Tokens, Token{
			Kind:  EOF,
			Start: s.idx,
			End:   s.idx,
		})
		s.idx += 1 // now it is invalid
	}
	return false, 0
}

func (s *State) handleTerminate() {
	lastToken := s.lastToken()
	if shouldTerminate(lastToken) {
		term := Token{
			Kind:  Terminator,
			Start: s.idx,
			End:   s.idx,
		}
		s.Tokens = append(s.Tokens, term)
	}
}

func (s *State) skipWs() {
	curChar := s.src[s.idx]

	for s.idx < len(s.Tokens) && isWs(curChar) {
		switch curChar {
		case '\n':
			s.handleTerminate()
			_, curChar = s.advanceIdx()
		case '\t', '\r', ' ':
			_, curChar = s.advanceIdx()
		default:
			return
		}
	}
}

func (s *State) lexNumber()

func (s *State) lexString()

func (s *State) lexChar()

func (s *State) lexName()

func (s *State) lexOperator() {
	curChar =
}

// case '/':
// 		ok, peeked := s.peekChar()
// 		if !ok || peeked != '/' {
// 			return
// 		}
//
// 		s.advanceIdx()
// 		ok, curChar = s.advanceIdx()
// 		if ok {
// 			for ok && curChar != '\n' {
// 				ok, curChar = s.advanceIdx()
// 			}
// 			s.advanceIdx() // attempt to skip the newline
// 		}

func InitState(source []byte) *State {
	return &State{
		Tokens:     make([]Token, 0),
		Diagnostic: make([]Diagnostic, 0),
		src:        source,
		idx:        0,
	}
}

func Lex(s *State, source []byte) {
	for s.idx < len(s.src) {
		s.skipWs()

		curChar := s.src[s.idx]

		switch curChar {
		case '+', '-', '*',
			'/', '%', '&',
			'|', '^', '~',
			'=', '!', '?',
			'<', '>', '.',
			'(', ')', '[',
			']', '{', '}',
			'@', ',':
			s.lexOperator()
		default:
			if isDigit(curChar) {
				s.lexNumber()
			} else if isAlphaUnderscore(curChar) {
				s.lexName()
			} else {
				invalid := Token{
					Kind:  Invalid,
					Start: s.idx,
					End:   s.idx + 1,
				}
				s.Tokens = append(s.Tokens, invalid)
				s.Diagnostic = append(s.Diagnostic, Diagnostic{
					Start: invalid.Start,
					End:   invalid.End,
					Code:  InvalidToken,
				})
				s.idx += 1
			}
		}
	}
}
