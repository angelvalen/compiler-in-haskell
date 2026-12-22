# Lexical Specification

## 1. Whitespace and Comments

The scanner ignores:
- Spaces (` `).
- Newlines (`\n`).
- Single-line comments, beginning with `//` and continuing until the end of the line.

Tabs and other whitespace characters are not supported.

## 2. Identifiers

Identifiers must begin with a lowercase ASCII letter, followed by zero or more ASCII letters, digits, or underscores.

```regex
[a-z][a-zA-Z0-9_]*
```

Keywords are reserved words and cannot be used as identifiers.

## 3. Literals

### Integer literals

A sequence of one or more decimal digits.

```regex
[0-9]+
```

### String literals

A sequence of characters enclosed in double quotes. Strings cannot contain newlines or unescaped double quotes. Escape sequences are not interpreted.

```regex
"[^"\n]*"
```

### Character literals

A single character enclosed in single quotes, or the special escape sequence `\n`.

```regex
'([^'\n]|\\n)'
```

Other escape sequences are not supported.

## 4. Operators

| Token | Lexeme |
|---|---|
| Increment | `++` |
| Decrement | `--` |
| Addition | `+` |
| Subtraction | `-` |
| Multiplication | `*` |
| Division | `/` |
| Modulo | `%` |
| Exponentiation | `^` |
| Logical OR | `||` |
| Logical AND | `&&` |
| Logical NOT | `!` |
| Not equal | `!=` |
| Equal | `==` |
| Assignment | `=` |
| Less than | `<` |
| Less than or equal | `<=` |
| Greater than | `>` |
| Greater than or equal | `>=` |

## 5. Delimiters

| Token | Lexeme |
|---|---|
| Comma | `,` |
| Semicolon | `;` |
| Colon | `:` |
| Left parenthesis | `(` |
| Right parenthesis | `)` |
| Left bracket | `[` |
| Right bracket | `]` |
| Left brace | `{` |
| Right brace | `}` |

## 6. Error Handling

The scanner reports lexical errors for:
- Unexpected characters.
- Unterminated string literals.
- Unterminated character literals.
- Invalid character literals (containing more than one character or an unsupported escape sequence).

Errors include the source line and column where the problematic token begins.

## 7. End of Input

At the end of the source file, the scanner emits an EOF token containing the position immediately following the last consumed character.