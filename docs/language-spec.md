# Language Specification

## 1. Overview

This language is a statically and strictly typed imperative programming language inspired by the B-Minor language in *Introduction to Compilers and Language Design* by Douglas Thain. It is designed as a small language for exploring the implementation of a compiler.

It supports basic data types, fixed-size arrays, expressions, control-flow statements, and recursive functions. Its syntax is C-like in its expressions and statements.

The language intentionally omits some features of B-Minor to keep the implementation manageable.

## 2. Data Types

The language provides four primitive types:

- `integer`: signed integer values.
- `boolean`: logical values, either `true` or `false`.
- `char`: individual characters.
- `string`: immutable strings of characters.

It also supports `void` as a function return type.

### Arrays

Arrays are fixed-size collections of elements of the same type. They can be declared with an initial value or without one.

Arrays may be multidimensional through nested array types.

An array initializer must contain exactly as many elements as the declared array size.

Examples:

```c
numbers: array [5] integer = {1, 2, 3, 4, 5};
matrix: array [4] array [4] integer;
```

## 3. Variables and Declarations

Variables are declared using a name, followed by a colon and their type. An optional initializer may be provided.

```c
x: integer;
y: integer = 10;
flag: boolean = true;
```

Declarations are allowed at the global scope and within function bodies.

Variables must be declared before they are used. Their types are determined at declaration time and cannot change.

## 4. Expressions and Operators

The language supports the following operators:

| Operators | Description |
|---|---|
| `[]`, `()` | Array indexing, function calls |
| `++`, `--` | Postfix increment and decrement |
| `-`, `!` | Unary negation, logical NOT |
| `^` | Exponentiation |
| `*`, `/`, `%` | Multiplication, division, modulus |
| `+`, `-` | Addition, subtraction |
| `<`, `<=`, `>`, `>=` | Relational comparisons |
| `==`, `!=` | Equality comparisons |
| `&&`, `||` | Logical AND, OR |
| `=` | Assignment |

Operators follow the precedence and associativity rules defined by the language grammar.

### Type Rules

The language uses strict type checking:

- Arithmetic operators operate on integers.
- Logical operators operate on booleans.
- Comparisons require operands of compatible types; values of different types cannot be compared.
- Assignments require the assigned expression to have the same type as the target.
- Function arguments must match the corresponding parameter types.

Implicit type conversions are not supported.

## 5. Statements and Control Flow

The language supports the following statements:

- **Expression statements:** evaluate expressions, including assignments and function calls.
- **Variable declarations:** introduce local variables and arrays.
- **Conditional statements:** `if` and `if-else`.
- **Iteration:** `for` loops.
- **Return statements:** return a value from a function, or terminate a `void` function.
- **Print statements:** output a comma-separated sequence of expressions.
- **Compound statements:** group statements using braces `{}`.

The `print` statement accepts expressions of any type and produces their corresponding textual representation.

Example:

```c
print "Result: ", result, "\n";
```

## 6. Functions

Functions have a name, a return type, a parameter list, and a body.

Parameters are declared using the same name-and-type notation as variables. Functions may have any number of parameters, including none.

Example:

```c
sum: function integer (a: integer, b: integer) = {
    return a + b;
}
```

Functions may call themselves recursively.

Function prototypes may also be declared without providing an implementation:

```c
sum: function integer (a: integer, b: integer);
```

The return type must be one of the primitive types or `void`.

## 7. Program Structure

A program consists of global variable declarations, function prototypes, and function definitions.

A valid program must define a `main` function returning an integer. It may have no parameters or accept command-line arguments.

Function definitions cannot be nested.

## 8. Scope and Type System

Variables have block scope. A variable declared inside a block is accessible within that block and its nested blocks.

The type system is static and strict. Types are checked during compilation, and invalid operations or incompatible assignments must be reported as type errors.

No implicit conversions between types are performed.