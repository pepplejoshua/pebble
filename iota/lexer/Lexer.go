package lexer

type DiagnosticCode uint8

const (
	InvalidToken DiagnosticCode = iota
	UnimplementedOperator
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
	SeenEof    bool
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
		RCurlyBrace,
		RSquareBracket,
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

func (s *State) curChar() byte {
	return s.src[s.idx]
}

func (s *State) advanceIdx() (bool, byte) {
	if s.idx+1 < len(s.src) {
		s.idx += 1
		return true, s.src[s.idx]
	} else if s.idx == len(s.src)-1 && !s.SeenEof {
		s.SeenEof = true
		// EOF
		s.handleTerminate()
		s.Tokens = append(s.Tokens, Token{
			Kind:  EOF,
			Start: s.idx,
			End:   s.idx,
		})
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
	curChar := s.curChar()

	for !s.SeenEof && isWs(curChar) {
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

func makeToken(kind Kind, start int, end int) Token {
	return Token{
		Kind:  Comma,
		Start: start,
		End:   end,
	}
}

func (s *State) lexNumber()

func (s *State) lexString()

func (s *State) lexChar()

func (s *State) lexName()

func (s *State) lexOperator() {
	curChar := s.curChar()

	switch curChar {
	case '+':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(PlusAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(Plus, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '-':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(MinusAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(Minus, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '*':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(MultAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(Mult, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '/':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(DivAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else if ok && peeked == '/' {
			s.advanceIdx()
			ok, curChar := s.advanceIdx()
			if ok {
				for ok && curChar != '\n' {
					ok, curChar = s.advanceIdx()
				}
				s.advanceIdx() // attempt to skip the newline
			}
		} else {
			token := makeToken(Div, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '%':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(ModuloAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(Modulo, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '&':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(BitwiseAndAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(BitwiseAnd, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '|':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(BitwiseOrAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(BitwiseOr, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '^':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(BitwiseXorAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(BitwiseXor, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '~':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(BitwiseNotAssign, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(BitwiseNot, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '=':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(CompEqual, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else if ok && peeked == '>' {
			token := makeToken(FatArrow, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(Assign, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '!':
		token := makeToken(OptionalUnwrap, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '?':
		token := makeToken(ResultUnwrap, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '<':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(LessEqual, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(LessThan, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '>':
		ok, peeked := s.peekChar()
		if ok && peeked == '=' {
			token := makeToken(GreaterEqual, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(GreaterThan, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '.':
		ok, peeked := s.peekChar()
		if ok && peeked == '.' {
			token := makeToken(Range, s.idx, s.idx+2)
			s.advanceIdx()
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		} else {
			token := makeToken(MemberAccess, s.idx, s.idx+1)
			s.advanceIdx()
			s.Tokens = append(s.Tokens, token)
		}
	case '(':
		token := makeToken(LParen, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case ')':
		token := makeToken(RParen, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '[':
		token := makeToken(LSquareBracket, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case ']':
		token := makeToken(RSquareBracket, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '{':
		token := makeToken(LCurlyBrace, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '}':
		token := makeToken(RCurlyBrace, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case '@':
		token := makeToken(At, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	case ',':
		token := makeToken(Comma, s.idx, s.idx+1)
		s.advanceIdx()
		s.Tokens = append(s.Tokens, token)
	default:
		invalid := makeToken(Invalid, s.idx, s.idx+1)
		s.Tokens = append(s.Tokens, invalid)
		s.Diagnostic = append(s.Diagnostic, Diagnostic{
			Start: invalid.Start,
			End:   invalid.End,
			Code:  UnimplementedOperator,
		})
		s.advanceIdx()
	}
}

func InitState(source []byte) *State {
	return &State{
		Tokens:     make([]Token, 0),
		Diagnostic: make([]Diagnostic, 0),
		src:        source,
		idx:        0,
		SeenEof:    false,
	}
}

func Lex(s *State, source []byte) {
	for s.idx < len(s.src) {
		s.skipWs()

		curChar := s.curChar()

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
				s.advanceIdx()
			}
		}
	}
}
