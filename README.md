# J-- Compiler · Haskell → JVM

A complete compiler for **J--**, a small statically typed imperative language, written in **Haskell**. It goes all the way from source code to real **JVM bytecode**: lexing with **Alex**, parsing with **Happy**, semantic analysis with type checking and implicit conversions, and code generation for the **Jasmin** assembler.

Built for the Compilers course of the Computer Science program at UDESC (Brazil).

```
source.j--  →  Lexer (Alex)  →  Parser (Happy)  →  AST  →  Semantic analysis  →  CodeGen  →  source.j  →  Jasmin  →  .class  →  java
```

## Example

```c
int fat(int n) {
  if (n <= 1) { return 1; }
  return n * fat(n - 1);
}

double media(int a, double b) {
  double r;
  r = (a + b) / 2;      // int + double: a is promoted to double
  return r;
}

{
  int i, soma;
  print("fatorial de 5:");
  print(fat(5));        // 120
  print(media(3, 4.5)); // 3.75

  i = 0;
  soma = 0;
  while (i < 10 && !(i == 7)) {
    soma = soma + i;
    i = i + 1;
  }
  print(soma);          // 21
}
```

The recursive `fat` above compiles to this Jasmin code:

```
.method public static fat(I)I
	.limit stack 100
	.limit locals 1
	iload 0
	iconst_1
	if_icmple l0
	goto l1
l0:
	iconst_1
	ireturn
	...
	iload 0
	iload 0
	iconst_1
	isub
	invokestatic geracao/fat(I)I
	imul
	ireturn
.end method
```

## The language

| Feature | Details |
|---|---|
| Types | `int`, `double`, `string`, `void` |
| Functions | typed parameters and return values, recursion, procedure calls (`void`) |
| Control flow | `if` / `else`, `while`, `do { } while ( )`, `return` |
| Arithmetic | `+ - * /` and unary `-`, with the usual precedence |
| Relational | `== /= < > <= >=` (also on strings, via `String.compareTo`) |
| Logical | `&& \|\| !` |
| I/O | `print(expr)` and `read(var)` (via `java.util.Scanner`) |

A program is a list of functions followed by a main block `{ ... }`.

## Semantic analysis

The type checker walks the AST, decorates it with the conversions it needs and accumulates every error and warning instead of stopping at the first one. Errors and warnings are collected with a small custom monad (`Result`) that carries an error flag and a log next to the value.

**Errors**: undeclared variables or functions, duplicate declarations, incompatible operand types (e.g. `string + int`), wrong number of arguments, `return` with or without a value in the wrong kind of function, printing a `void` expression.

**Implicit conversions**: `int → double` is inserted automatically (`i2d`). `double → int` is allowed but emits a **warning** about possible precision loss (`d2i`).

If there are errors, compilation stops before code generation. See `testes/erros.j--` for a file that triggers each of them.

## Project structure

| File | Role |
|---|---|
| `Lexer.x` | Lexical analyzer (Alex) |
| `Parser.y` | Grammar and parser (Happy) producing the AST |
| `AST.hs` | Abstract syntax tree types |
| `Semantico.hs` | Type checking, symbol tables, implicit conversions |
| `Result.hs` | Monad that accumulates errors and warnings |
| `CodeGen.hs` | Jasmin code generation (stack machine, labels, method descriptors) |
| `Main.hs` | Runs the pipeline and prints each stage |
| `testes/` | Sample programs (`ok.j--`, `geracao.j--`, `erros.j--`, `params.j--`) |

## Building and running

Requirements: [GHC](https://www.haskell.org/ghcup/), Alex, Happy and Java.

```bash
# generate the lexer and parser, then compile
alex Lexer.x
happy Parser.y
ghc Main.hs -o jmm

# compile a J-- program (writes testes/geracao.j)
./jmm testes/geracao.j--

# assemble to JVM bytecode and run
java -jar jasmin.jar testes/geracao.j
java geracao
```

The compiler prints every stage along the way: the token list, the AST, the semantic analysis report, the final AST with conversions and the generated Jasmin code.

## Credits

`jasmin.jar` is the [Jasmin](https://jasmin.sourceforge.net/) JVM assembler by Jonathan Meyer, included here for convenience.

---

Diogo Schott · [diogoschott.github.io](https://diogoschott.github.io)
