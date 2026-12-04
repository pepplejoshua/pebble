package lexer

import "fmt"

type Kind uint8

const (
	// Keywords
	And Kind = iota
	As
	Break
	Const
	Continue
	Else
	Enum
	Extern
	Fn
	For
	If
	Impl
	Import
	In
	Let
	Match
	Not
	Or
	Pub
	Require
	Return
	Struct
	Trait
	Var
	While

	Name
	Int
	Float
	String
	Char
	True
	False

	LParen
	RParen
	LBracket
	RBracket
	LBrace
	RBrace
	Comma
	Member
	At
	Plus
	Minus
	Mult
	Div
	Modulo
	BitwiseAnd     // &
	BitwiseOr      // |
	BitwiseXor     // ^
	BitwiseNot     // ~
	OptionalUnwrap // !
	ResultUnwrap   // ?
	Less
	Greater
	Range         // ..
	FatArrow      // =>
	CompEqual     // ==
	CompNEqual    // !=
	LessEqual     // <=
	GreaterEqual  // >=
	LeftBitShift  // <<
	RightBitShift // >>

	Terminator
	Invalid
	EOF
)

type Token struct {
	Kind  Kind
	Start int
	End   int // Non-inclusive
}

func (t *Token) ToString(s *State) string {
	switch t.Kind {
	case And:
		return "and"
	case As:
		return "as"
	case At:
		return "@"
	case BitwiseAnd:
		return "&"
	case BitwiseNot:
		return "~"
	case BitwiseOr:
		return "|"
	case BitwiseXor:
		return "^"
	case Break:
		return "break"
	case Comma:
		return ","
	case CompEqual:
		return "=="
	case CompNEqual:
		return "!="
	case Const:
		return "const"
	case Continue:
		return "continue"
	case Div:
		return "/"
	case EOF:
		return "EOF"
	case Else:
		return "else"
	case Enum:
		return "enum"
	case Extern:
		return "extern"
	case FatArrow:
		return "=>"
	case Fn:
		return "fn"
	case For:
		return "for"
	case Greater:
		return ">"
	case GreaterEqual:
		return ">="
	case If:
		return "if"
	case Impl:
		return "impl"
	case Import:
		return "import"
	case In:
		return "in"
	case LBrace:
		return "{"
	case LBracket:
		return "["
	case LParen:
		return "("
	case LeftBitShift:
		return "<<"
	case Less:
		return "<"
	case LessEqual:
		return "<="
	case Let:
		return "let"
	case Match:
		return "match"
	case Member:
		return "."
	case Minus:
		return "-"
	case Modulo:
		return "%"
	case Mult:
		return "*"
	case Not:
		return "not"
	case OptionalUnwrap:
		return "!"
	case Or:
		return "or"
	case Plus:
		return "+"
	case Pub:
		return "pub"
	case RBrace:
		return "]"
	case RBracket:
		return "}"
	case RParen:
		return ")"
	case Range:
		return ".."
	case Require:
		return "require"
	case ResultUnwrap:
		return "?"
	case Return:
		return "return"
	case RightBitShift:
		return ">>"
	case Struct:
		return "struct"
	case Terminator:
		return "¬"
	case Trait:
		return "trait"
	case Var:
		return "var"
	case While:
		return "while"
	case False:
		return "false"
	case Char,
		Float,
		Int,
		Invalid,
		Name,
		String:
		return string(s.src[t.Start:t.End])
	case True:
		return "true"
	default:
		panic(fmt.Sprintf("unexpected lexer.Kind: %#v", t.Kind))
	}
}
