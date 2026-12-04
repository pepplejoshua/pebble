# iota lexer spec

The lexer reads one `.peb` file and returns two lists: tokens and errors.

## 1. Go interface

```go
type Kind uint8

type Token struct {
    Kind  Kind
    Start int
    End   int
}

type Diagnostic struct {
    Start   int
    End     int
    Message string
}

func Lex(source []byte) ([]Token, []Diagnostic)
```

`Start` and `End` are byte offsets. `source[token.Start:token.End]` gives the exact spelling from the file. A token stores no copy of its text.

For the file `let x = 1` with no final newline, `Lex` returns these tokens and no errors.

| Kind | Start | End | Source text |
|---|---:|---:|---|
| `LET` | 0 | 3 | `let` |
| `NAME` | 4 | 5 | `x` |
| `ASSIGN` | 6 | 7 | `=` |
| `INT` | 8 | 9 | `1` |
| `TERM` | 9 | 9 | empty |
| `EOF` | 9 | 9 | empty |

Every file gets exactly one `EOF`. An empty file gives just `EOF`.

## 2. Words

A word starts with `A`–`Z`, `a`–`z`, or `_`. The rest can also contain digits. Read the whole word, then look it up.

| Source | Token |
|---|---|
| `for` | `FOR` |
| `format` | `NAME` |
| `true`, `false` | `BOOL` |
| `x`, `_`, `Vec2`, `i32`, `Self`, `Result` | `NAME` |

Give each of these keywords its own token kind.

```text
and     as       break    const    continue    else    enum
extern  fn       for      if       impl        import  in
let     match    not      or       pub         require return
struct  trait    var      while
```

Spelling is case-sensitive. `For` is a `NAME`.

## 3. Symbols

Each spelling below produces one token.

```text
(   )   [   ]   {   }   ,   .   @
+   -   *   /   %   &   |   ^   ~
=   !   ?   <   >
..  =>  ==  !=  <=  >=  <<  >>
```

Check the next byte before you emit a symbol. For example, at `!`, emit `!=` if the next byte is `=`. Otherwise, emit `!`. At `/`, a second `/` starts a comment. `@[` produces two tokens, `@` and `[`. A written `;` produces an error in this draft.

## 4. Spaces, comments, and line endings

Skip spaces and tabs. Skip `//` and everything after it up to the line ending. Process that line ending normally.

`\n` is a line feed. `\r` is a carriage return. Count `\n` and the pair `\r\n` as one line ending each. Skip a lone `\r` as whitespace.

At a line ending or at the end of the file, **emit `TERM` only if the last token was one of these**.

```text
NAME  INT  FLOAT  STRING  BOOL  BREAK  CONTINUE  RETURN  )  ]  }  ?  !
```

Give `TERM` an empty span at the start of the line ending or at the end of the file. After emitting `TERM`, the last token is now `TERM`, so blank lines add nothing. Apply the same rule inside `()` and `[]`.

In this table, `\n` stands for an actual line break. Symbols stand for their token kinds.

| Source | Complete token output |
|---|---|
| `a +\nb` | `NAME(a) + NAME(b) TERM EOF` |
| `a\n+ b` | `NAME(a) TERM + NAME(b) TERM EOF` |
| `f(\n1,\n)` | `NAME(f) ( INT(1) , ) TERM EOF` |
| `f(\n1\n)` | `NAME(f) ( INT(1) TERM ) TERM EOF` |
| `x // note\n\n` | `NAME(x) TERM EOF` |
| `// note` | `EOF` |

Both `f` examples produce **zero lexer errors**. The parser gets the tokens shown.

## 5. Numbers

Start a number at a decimal digit. Keep its original spelling. The lexer does not need to convert it to a Go number.

| Source | Tokens before line ending or EOF |
|---|---|
| `42` | `INT(42)` |
| `2_147_483_648` | `INT(2_147_483_648)` |
| `-7` | `- INT(7)` |
| `0.25` | `FLOAT(0.25)` |
| `1e-3` | `FLOAT(1e-3)` |
| `0..10` | `INT(0) .. INT(10)` |
| `1.0..2.0` | `FLOAT(1.0) .. FLOAT(2.0)` |
| `1.` | `INT(1) .` |
| `.5` | `. INT(5)` |
| `pair.0.1` | `NAME(pair) . INT(0) . INT(1)` |

Three rules cover the cases above.

- Read digits and underscores. Each underscore must have a digit on both sides.
- Include `.` in a number only when the next byte is a digit. If the previous token was a single `.`, read only the integer part. This keeps `pair.0.1` as two field selections.
- For an exponent, consume `e` or `E`, an optional `+` or `-`, then digits. A number with a fraction or an exponent produces `FLOAT`.

`1__2` and `12_` each produce one `INT` and one diagnostic for the misplaced underscore. `1e+` produces one `FLOAT` and one diagnostic for the missing exponent digits. The token covers the whole number in each case. A large, correctly spelled integer still produces `INT`.

## 6. Strings

An opening `"` starts a string. Read through the closing `"`. Emit one `STRING` token whose span includes both quotes. Keep the original UTF-8 bytes and escape spellings.

| Source | Output |
|---|---|
| `"café"` | One `STRING`, seven bytes including the quotes |
| `"a\nb"` | One `STRING`. The backslash and `n` remain in the source text. |
| `"//"` | One `STRING` |
| `"\q"` | One `STRING` and an unknown-escape diagnostic covering `\q` |

Recognize `\"`, `\\`, `\n`, `\r`, `\t`, and `\0`. After a bad escape, keep scanning the string. If a line ending or EOF comes before the closing quote, emit `STRING` for the text read so far and report an unterminated string at the opening quote. Leave the line ending for the normal newline rule.

## 7. Errors

Keep the token kind when a literal contains an error. Return a separate `Diagnostic` with the byte range of the problem and a short message. The normal newline rule still applies to the token. Use `INVALID` only when the input has no token kind. For an unexpected character, consume it, report it, and continue. For an invalid UTF-8 byte, report its position and consume at least that byte. Always reach `EOF`.

| Source | Expected result |
|---|---|
| `x $ y` | `NAME(x) INVALID($) NAME(y) TERM EOF` and one error at `$` |
| `"abc` | `STRING TERM EOF` and one unterminated-string error at the opening quote |
| `"\q"\nx` | `STRING TERM NAME(x) TERM EOF` and one error at `\q` (here `\n` is a line break) |
| `let = 7` | `LET ASSIGN INT(7) TERM EOF` and **zero lexer errors** |

### Diagnostic output

The compiler prints each lexer diagnostic on three lines. The first line gives `file:line:column: message`. Line and column numbers start at 1 and point to the start of the diagnostic. The second line shows the source line. The third line uses carets (`^`) to underline the reported text. For an empty range, print one caret at that position.

```text
main.peb:1:13: unknown escape '\q'
let s = "bad\q"
            ^^
```

Here the `STRING` token covers bytes `[8, 15)`. The diagnostic covers bytes `[12, 14)`, so only `\q` gets an underline.

The newline rule comes from the [iota README](/Users/iwarilama/Desktop/Code/pebble/iota/README.md). ASCII names, decimal-only numbers, exponent spelling, the escape list, and rejection of a written `;` are proposed defaults for the first lexer.
