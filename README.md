# hssbpl

hssbpl is a compiler and interpreter for SBPL, a small, statically typed, stack-based programming language. The compiler is written in Haskell and compiles `.sbpl` source files into NASM assembly for Linux x86-64. NASM and `ld` then produce a native executable without a C runtime.

SBPL uses postfix notation: values are pushed onto a data stack, and operators and function calls consume their arguments from that stack. The language supports functions with declared stack effects, local and global bindings, typed pointers, arrays, structs, conditionals, loops, and a simple source preprocessor. Its standard library is itself written in SBPL.

## Requirements and build

- Linux on x86-64
- GHC, including the Haskell `split` package
- NASM and GNU `ld` (binutils)
- Python 3 and pytest to run the test suite

Clone the repository and build the compiler from its root directory:

```sh
git clone https://github.com/omyyys/hssbpl.git
cd hssbpl
make
```

This invokes GHC on `src/Main.hs` and produces `./hssbpl`.

```sh
./hssbpl tests/native/hello_world.sbpl
./tests/native/hello_world
```

By default the compiler writes an assembly file (`tests/native/hello_world.asm` in this example), assembles it to an object file, links an executable next to the input, and removes the object file.

To compile and immediately execute a program:

```sh
./hssbpl --run tests/native/hello_world.sbpl
```

The built-in interpreter uses the same parser and type checker as the compiler, then runs the program directly without generating assembly or an executable. It reports runtime errors such as division by zero with their source locations.

```sh
./hssbpl --interpret tests/native/hello_world.sbpl
```

Use `--` after the filename to pass arguments to the interpreted program. `--interpret` cannot be combined with `--run` or `--unsafe`.

The command-line options are:

| Option | Effect |
| --- | --- |
| `-r`, `--run` | Run the generated executable after compilation. |
| `-s`, `--silent` | Suppress compiler status messages. |
| `--no-asm` | Remove the generated `.asm` file after linking. |
| `--interpret` | Run the interpreter instead of generating code. |
| `--unsafe` | Skip the type-checking pass. |

Exactly one input file is required. The compiler uses NASM's `elf64` format and links with `ld`, rather than targeting another operating system or architecture.

## SBPL basics

Here is a complete program:

```sbpl
include "stdio.sbpl"

func square int64 : int64 in
    dup *
end

5 square puti64
```

It prints `25`. `5` pushes a value, `square` calls a function, and `puti64` prints and consumes the result. There are no argument lists or expression parentheses: `3 4 +` means `3 + 4`, and `3 4 + 2 *` means `(3 + 4) * 2`. Words and operators should be separated by whitespace. A semicolon begins a comment extending to the end of the line.

### Values, types, and operators

The core types are `int64`, `float64`, `char`, and pointers written `ptr@T`, including nested forms such as `ptr@ptr@char`. `ptr@any` is an opaque pointer type; cast it to a concrete pointer type before dereferencing it. String literals are null-terminated character arrays and evaluate to character pointers. `bool` (`int64`), `string` (`ptr@char`), `true`, `false`, and `NULL` are definitions supplied by `std/prelude.sbpl`, not separate built-in types or literals.

Arithmetic (`+`, `-`, `*`, `/`, `%`), comparisons (`=`, `!=`, `<`, `<=`, `>`, `>=`), bitwise operations (`&`, `|`, `~`, `<<`, `>>`), and logical operations (`!`, `&&`, `||`) use postfix notation. Arithmetic and comparisons work with supported `int64` or `float64` operands; `%` and the bitwise operators operate on integers. `int64`, `float64`, `char`, and `ptr@T` are also used as casts.

Common stack operators are `dup` (duplicate the top value), `drop` (discard it), `swap` (exchange the top two), `over` (copy the second value to the top), and `reach` (move the third value to the top). The built-in `print` prints an integer followed by a newline; the library provides other output functions.

### Bindings and memory

`let` consumes stack values and binds them to names. Names can be rebound with another `let`:

```sbpl
5 6 let x y
x y + print       ; 11

10 let x
x print          ; 10
```

`var name T` reserves one object of type `T`; `declare name T count` reserves an array of `count` such objects. Referencing either name pushes its address (`ptr@T`). The count is a compile-time postfix integer expression, which may use constants expanded by `define`.

`??` reads through a typed pointer and `!!` stores a value through it. The standard prelude provides indexed helpers such as `int64??`, `int64$$`, `char??`, and `char$$`:

```sbpl
include "prelude.sbpl"

declare numbers int64 4
numbers 0 42 int64$$
numbers 0 int64?? print   ; 42
```

### Structs

Declare a struct at the top level with a name and a type for each field.

```sbpl
struct Point in
    x int64
    y int64
end

var p Point
p Point.x 10 !!
p Point.y 20 !!
p Point.x ?? p Point.y ?? + print   ; 30
sizeof@Point print                  ; 16
```

`p` pushes a `ptr@Point`. The word `Point.x` consumes that pointer and pushes a `ptr@int64` to the field. Use `??` and `!!` to read and write individual fields. Whole structs cannot be loaded or stored on the stack. Functions take and return struct pointers such as `ptr@Point`.

`sizeof@Point` gives the size in bytes, including alignment padding. With `declare points Point 3`, `points 1 +` points to the second element. Structs can contain other structs inline. Recursive links must use pointers, as in `struct Node in value int64 next ptr@Node end`.

### Functions and control flow

A function declares the types it consumes before `:` and the types it leaves on the stack after it. Either side can be empty:

```sbpl
func add_three int64 : int64 in
    3 +
end

func greet : in
    "Hello" puts
end
```

A function is invoked by writing its name. The type checker tracks stack types through operations, validates function inputs and outputs, and requires compatible stack effects across control-flow branches and loops; `--unsafe` bypasses these checks.

Conditions consume the value produced before `then` or `do`. Zero is false; nonzero is true:

```sbpl
10 let n

while n 0 > do
    n print
    n 1 - let n
end

if n 0 = then
    "Finished" puts
else
    "Unexpected value" puts
end
```

### Includes and definitions

`include "file.sbpl"` inserts another source file during lexing, and repeated includes of the same resolved file are skipped. `define NAME replacement` creates a textual macro expanded by the lexer; definitions can refer to other definitions:

```sbpl
define SIZE 8
define DOUBLE dup +

SIZE DOUBLE print   ; 16
```

`include` and `define` are preprocessing directives, not runtime operations. The standard library uses them for type aliases, constants, and short utility expressions.

## Standard library

`include` looks first in the directory of the including file, then in `std/` next to the `hssbpl` executable.

| Module | Contents |
| --- | --- |
| `linux.sbpl` | Wrappers for Linux system calls (I/O, processes, memory, time). |
| `prelude.sbpl` | Common aliases and constants, typed memory access, character predicates, process and time helpers. |
| `string.sbpl` | Memory and C-style string operations, searching, copying, and integer conversion. |
| `stdio.sbpl` | Console/file I/O and printing integers, floats, characters, and strings. |
| `malloc.sbpl` | `malloc`, `calloc`, `realloc`, and `free` |
| `math.sbpl` | Mathematical constants and functions, including trigonometry, powers, and logarithms. |
| `random.sbpl` | Seeded pseudorandom integers and floating-point values. |
| `complex.sbpl` | Heap-allocated complex values and arithmetic. |

These modules are implementations in SBPL rather than bindings to libc. Higher-level modules include their own dependencies, so most programs only need to include the library modules they use directly.

## Examples

`examples/` contains larger programs demonstrating the language.

Compile and run an example in the same way as any other source file, for instance:

```sh
./hssbpl -r examples/rule110.sbpl
```

## Tests

From the repository root, install the test dependencies and run pytest. The suite builds its own compiler in a temporary directory and links `std/` there automatically.

```sh
python3 -m pip install -r requirements-dev.txt
python3 -m pytest
```

Use `python3 -m pytest -m native` or `python3 -m pytest -m interpreter` to run one backend, or `python3 -m pytest -k struct` to focus on structs.

| Fixture directory | Backends | Expected result |
| --- | --- | --- |
| `tests/shared/`, `tests/native/` | Both | Exact stdout in a matching `.txt` file |
| `tests/interpreter/` | Interpreter | Exact stdout in a matching `.txt` file |
| `tests/errors/typecheck/` | Both | First diagnostic in a matching `.err` file |
| `tests/errors/runtime/` | Interpreter | First diagnostic in a matching `.err` file |

To add a case, place a `.sbpl` program and its expected result in the same directory with the same base name. For diagnostics, omit the filename and start with the line and column.

Run `python3 -m pytest --update-golden` to regenerate expected stdout. For programs tested on both backends, pytest checks that their outputs agree before writing the `.txt` file. Review the changes before committing. The command leaves `.err` files unchanged.
