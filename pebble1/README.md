# Pebble 1
A statically-typed systems programming language built from scratch in C using a multi-pass compiler architecture.

Pebble compiles to C, providing low-level control with modern language features including modules, optionals, slices, defer statements, and a context-based allocator system inspired by Odin.

## Quick Start

Run these commands from this directory. The compiler reads imports from `std/`
beside its binary.

### Building
```sh
make          # Build pebcv1
make clean    # Clean build artifacts
make install  # Build and install the peb compiler and std lib to your bin/ path
```

### Usage
```sh
# Build and run an example
./pebcv1 examples/bubble_sort.peb -o bubble_sort
./bubble_sort

# Build to a specific executable path
./pebcv1 program.peb -o myapp

# Generate C without building an executable
./pebcv1 program.peb --generate-only -c out.c

# Just check for errors
./pebcv1 program.peb --check-only

# Link with libraries
./pebcv1 program.peb -l pthread -L /usr/local/lib -I /usr/local/include
```

## Language Features

### Basic Syntax

**Functions:**
```go
// Regular function
fn add(a int, b int) int {
    return a + b;
}

// Expression function (auto-returns)
fn square(x int) int => x * x;

// Variadic function
fn sum(...values []int) int {
    // Implementation
}

// Generic function
fn map[T, Ret](items []T, operation fn(T) Ret) []Ret {
    var result = (mem::new(items.len * sizeof Ret) as *Ret)[:items.len];

    loop 0..items.len : i {
        result[i] = operation(items[i]);
    }

    return result;
}
```

**Variables:**
```go
let name = "hello";    // Immutable
var count = 42;        // Mutable
let pi = 3.14;         // Type inference
var x i32 = 100;       // Explicit type
```

**Control Flow:**
```go
fn max(a int, b int) int {
    if a > b {
        return a;
    } else {
        return b;
    }
}

fn factorial(n int) int {
    var result = 1;
    while n > 1 {
        result = result * n;
        n = n - 1;
    }
    return result;
}

// Range loop (exclusive)
fn print_numbers() void {
    loop 0..10 {
        print iter;  // iter is implicit loop variable
    }
}

// Range loop (inclusive)
fn sum_range(start int, end int) int {
    var total = 0;
    loop start..=end {
        total = total + iter;
    }
    return total;
}

// Range loop with custom iterator name
fn print_with_custom_var() void {
    loop 0..5 : i {
        print i;
    }
}

// For loop
fn print_range(start int, end int) void {
    for var i = start; i < end; i++ {
        print i;
    }
}

// While loop with break/continue
fn search(arr []int, target int) bool {
    var i = 0;
    while i < arr.len {
        if arr[i] == target {
            return true;
        }
        i++;
    }
    return false;
}
```

### Types

#### Primitive Types
- `int`, `uint` - Machine-sized signed and unsigned integers
- `i8`, `i16`, `i32`, `i64` - Fixed-size signed integers
- `u8`, `u16`, `u32`, `u64` - Fixed-size unsigned integers
- `f32`, `f64` - 32-bit and 64-bit floating point
- `bool` - Boolean values (`true`/`false`)
- `char` - Single character
- `str` - String literals (null-terminated C strings)
- `void` - No return value

#### Composite Types

**Pointers:**
```go
var x int = 42;
var ptr *int = &x;      // Address-of
var value int = *ptr;   // Dereference
```

**Arrays:**
```go
var arr [5]int = [1, 2, 3, 4, 5];
var repeated [10]int = [0; 10];  // [0, 0, 0, ...]
var elem int = arr[2];
```

**Slices:**
```go
var numbers []int;
var subset = arr[1:4];   // Slice from index 1 to 3
var prefix = arr[:3];    // First 3 elements
var suffix = arr[2:];    // From index 2 to end
```

**Structs:**
```go
type Point = struct {
    x f64;
    y f64;
};

var p Point = Point.{ x = 10.0, y = 20.0 };
var px = p.x;

// Generic structs
type Entry[K, V] = struct {
    key    K;
    value  V;
    state  EntryState;
};

type HashMap[K, V] = struct {
    entries *Entry[K, V];
    len     uint;       // number of OCCUPIED entries
    cap     uint;       // number of slots in table
    hash_fn fn (K) u64;
    eq_fn   fn (K, K) bool;
    backing Allocator;
};

var names = HashMap.[str, int]{
	entries = nil,
	len = 0,
	cap = 0,
	hash_fn = hash::hash_str,
	eq_fn = fn (a, b str) bool => libc::strcmp(a, b) == 0,
	backing = context.default_allocator,
};
```

**Tuples:**
```go
var pair (int, str) = (42, "hello");
var triple (int, int, int) = (1, 2, 3);
```

**Enums:**
```go
type Color = enum {
    RED,
    GREEN,
    BLUE
};

var output_col = Color.RED;
```

**Unions:**
```go
// Untagged union
type Value = union {
	int_val i32;
	float_val f32;
	bool_val bool;
};

var val = Value.{ int_val = 32 };
var other Value;
other.int_val = 32;
print other.float_val; // Undefined behaviour. Could be garbage data

// Tagged union
type Data = union enum {
	Int i32;
	Float f32;
	Bool bool;
};

var data = Data.{ Int = 42 };
//print data.Float; // Runtime error
print data.Int; // Safe

switch data {
    case Int: print `Got integer: {data.Int}`;
    case Float: print `Got Float: {data.Float}`;
    else: print `Got Bool: {data.Bool}`;
    // Can also be case Bool instead of the `else:` case
}

// Unions with methods (like structs)
type Result[T, E] = union enum {
    Ok T;
    Err E;

    // Associated function (constructor)
    fn ok(value T) Result[T, E] {
        return Result.[T, E]{ Ok = value };
    }

    // Instance method
    fn is_ok(self Result[T, E]) bool {
        switch self {
            case Ok: return true;
            case Err: return false;
        }
    }

    // Generic method
    fn map[U](self Result[T, E], f fn(T) U) Result[U, E] {
        switch self {
            case Ok: return Result.[U, E].ok(f(self.Ok));
            case Err: return Result.[U, E].err(self.Err);
        }
    }
};

var success = Result.[i32, str].ok(42);
var failure = Result.[i32, str].err("error");

print success.is_ok();  // true
print failure.is_ok();  // false

// Partially-generic method call
var doubled = success.map.[i32](fn(x i32) i32 => x * 2);
```

**Optionals:**
```go
var maybe ?int = some 42;
var nothing ?int = none;

// Force unwrap (runtime error if none)
var value int = maybe!;
```

**Function Types:**
```go
type BinaryOp = fn(int, int) int;

fn apply(op BinaryOp, a int, b int) int {
    return op(a, b);
}
```

#### Type Aliases

Pebble supports type aliases for creating alternative names for existing types:

```go
// Simple type alias
type MyInt = int;
type String = str;

// Alias to imported types
import "std:result";
type Result = result::Result;  // Alias to generic type declaration
type IntResult = Result[int, str];  // Alias to concrete instantiation

// Chain aliases
type S = String;
type MyString = S;

// Use aliases like the original type
var x MyInt = 42;
var success IntResult = Result.[int, str].ok(100);
```

### Pattern Matching

**Switch Statements:**
```go
fn classify(n int) str {
    switch n {
        case 0: return "zero";
        case 1: return "one";
        case 2: return "two";
        else: return "many";
    }
}
```

### Resource Management

**Defer Statement:**
```go
fn read_file(path str) void {
    var file = io::open(path, io::MODE_READ);
    defer io::close(file);  // Runs at end of scope

    // Use file...
    // close() automatically called even if early return
}
```

Deferred statements execute in LIFO order (Last In, First Out):
```go
defer print "third";
defer print "second";
defer print "first";
// Prints: first, second, third
```

### Type Casting & Operators

**Explicit Casting:**
```go
var x int = 42;
var y f64 = x as f64;
var ptr *void = &x as *void;
```

**Sizeof:**
```go
var size = sizeof int;
var custom_size = sizeof Point;
```

**Bitwise Operators:**
```go
var a = 0b1010;
var b = 0b1100;
var and = a & b;    // Bitwise AND
var or = a | b;     // Bitwise OR
var xor = a ^ b;    // Bitwise XOR
var not = ~a;       // Bitwise NOT
var shl = a << 2;   // Left shift
var shr = a >> 1;   // Right shift
```

**Increment/Decrement:**
```go
var i = 0;
i++;      // Postfix increment
i--;      // Postfix decrement
```

### Module System

**Importing Modules:**
```go
// Import from standard library
import "std:io";
import "std:mem";
import "std:string";

// Import from relative path
import "utils/math";
import "data/structures";

fn main() void {
    var s = string::new();
    string::push_str(s, "Hello");
    print string::to_str(s);
    string::delete(s);
}
```

### C Interoperability

**Extern Declarations:**
```go
// Single extern function
extern fn strlen(s str) uint;

// Extern block
extern {
    fn malloc(size uint) *void;
    fn free(ptr *void) void;
    fn memcpy(dst *void, src *void, n uint) *void;
}

// Extern with library name
extern "libm.so" {
    fn sqrt(x f64) f64;
    fn pow(base f64, exp f64) f64;
}

// Extern opaque types
extern {
    type FILE;
    type pthread_t;
}

// Extern variables and constants
extern {
    var errno i32;
    let stdin *FILE;
}
```

**Calling Conventions:**
```go
// C calling convention (for FFI)
fn "c" callback(value int) void {
    print value;
}

// Pebble calling convention (default, receives context)
fn allocate_data(size uint) *void {
    // `context` is implicitly available
    return context.default_allocator.alloc(
        context.default_allocator.ptr,
        size
    );
}
```

### The Context System

Pebble functions use a unique calling convention that passes a `context` parameter containing an allocator:

```go
fn use_allocator() void {
    // context.default_allocator is automatically available
    var data = context.default_allocator.alloc(
        context.default_allocator.ptr,
        1024
    );

    // Use data...

    context.default_allocator.free(
        context.default_allocator.ptr,
        data
    );
}
```

In C, this looks like:
```c
typedef struct {
  Allocator default_allocator;
} __pebble_context;

typedef struct Allocator {
  void *ptr;
  void *(*alloc)(__pebble_context, void *, size_t);
  void (*free)(__pebble_context, void *, void *);
} Allocator;
```

The context contains:
- `default_allocator` - An allocator with function pointers for `alloc` and `free`

This enables:
- Custom memory allocation strategies
- Dependency injection of resources
- Freestanding/embedded environments (empty context)

## Standard Library

### std:mem/arena
Arena allocator for efficient bulk memory allocation and deallocation in slabs:
```go
import "std:mem/arena";

var arena Arena;
arena::init(&arena, 4096, context.default_allocator);
defer arena::destroy(&arena);

var alloc = arena::allocator(&arena);
// Use alloc.alloc and alloc.free for allocations within the arena
```

### std:func
Functional programming utilities for working with slices:
```go
import "std:func";

var numbers = [1, 2, 3, 4, 5];
var doubled = func::map(numbers, fn(x int) int => x * 2);
var evens = func::filter(numbers, fn(x int) bool => x % 2 == 0);
var sum = func::reduce(numbers, 0, fn(acc int, x int) int => acc + x);
```

### std:hash
Hash functions for various data types (e.g., strings via FNV-1a, integers via splitmix64):
```go
import "std:hash";

var str_hash = hash::hash_str("hello");
var int_hash = hash::hash_int(42);
var bytes_hash = hash::hash_bytes(&data, len);
```

### std:hmap
Generic hash map data structure for key-value storage:
```go
import "std:hmap";

var map = hmap::new(hash::hash_str, fn(a str, b str) bool => libc::strcmp(a, b) == 0);
defer hmap::delete(&map);

map.insert("key", 42);
var value = map.get("key");
```

### std:io
File I/O operations:
```go
import "std:io";

// File operations
var file = io::open("data.txt", io::MODE_READ);
defer io::close(file);

var content = io::read_all(file);
var line = io::read_line(file);

// Path utilities
if io::exists("config.json") {
    print "Config found";
}

var is_directory = io::is_dir("/tmp");

// Directory operations
io::makedir("output");
io::delete("old.txt");
io::rename_path("old.txt", "new.txt");
```

### std:libc
Bindings to C standard library functions:
```go
import "std:libc";

var len = libc::strlen("hello");
var copy = libc::strcpy(dest, "source");
libc::free(libc::malloc(1024));
```

### std:math
Mathematical utilities and bindings to C math library functions:
```go
import "std:math";

var dist = math::sqrt(25.0);          // 5.0
var sine = math::sin(math::PI / 2);   // 1.0
var power = math::pow(2.0, 3.0);      // 8.0
var max_val = math::max(10, 20);      // 20
var clamped = math::clamp(15, 0, 10); // 10
```

### std:mem
Memory allocation utilities:
```go
import "std:mem";

var ptr = mem::new(1024);           // Allocate 1024 bytes
defer mem::delete(ptr);             // Free memory

var aligned = mem::align_up(size, 16);  // Align to 16 bytes
```

### std:set
Generic set data structure for unique key storage:
```go
import "std:set";

var s = set::new(hash::hash_str, fn(a str, b str) bool => libc::strcmp(a, b) == 0);
defer set::delete(&set);

s.insert("item");
if s.contains("item") {
    print "Found";
}
```

### std:string
Growable string type:
```go
import "std:string";

var s = string::new();
defer string::delete(s);

s.push_char('H');
s.push_str("ello");
print s.to_str(s);
```

### std:vec
Dynamic array (vector) type for resizable sequences:
```go
import "std:vec";

var v = vec::new.[int]();
defer vec::delete(&v);

v.push(10);
v.push(20);
var first = v.get(0);
v.remove(0);  // Remove element
```


## Compiler Options

### Basic Options
```sh
-v, --verbose              Enable verbose output
-w, --warnings             Enable C compiler warnings
--keep-c                   Keep generated C file (default)
--no-keep-c                Remove generated C file after compilation
--generate-only            Only generate C source without compiling
--compiler <compiler>      Specify C compiler (autodetects gcc/clang/cc)
-o <name>                  Output executable name (default: output)
-c <name>                  Output C file name (default: output.c)
--check-only               Verify the program without generating any source
```

### Library & Include Options
```sh
-l <library>               Link library (e.g., -l pthread)
-L <path>                  Add library search path
-I <path>                  Add include search path
--header <name>            Include local header in source
--sys-header <name>        Include system header in source
--cc-flags <flags>         Pass flags directly to the C compiler
```

### Module Paths
```sh
--std-path <path>          Location of std library (default: alongside compiler)
```

### Freestanding & Library Options
```sh
--freestanding             Generate freestanding code (no standard library)
--entry-point <symbol>     Entry point of your code (default: main)
--no-main                  No entry point. Compiles to object file only
--shared                   Compile as a shared library
```

### Release Modes
```sh
--debug                    Compile in debug mode
--release-small            Compile for a smaller binary
--release-safe             Compile with runtime safety features
--release                  Compile with standard release compiler flags
```

### Examples
```sh
# Compile with pthread
./pebcv1 server.peb -l pthread -o server

# Inspect the generated C without building
./pebcv1 mylib.peb --generate-only -c libmylib.c

# Build a release binary (no runtime safety checks)
./pebcv1 kernel.peb --release

# Add include/library search paths and link a library
./pebcv1 app.peb -I ./include -L ./lib -l mylib

# Inspect the generated C for debugging
./pebcv1 program.peb --generate-only -c program.c

# Check a module for errors without building anything
./pebcv1 module.peb --check-only
```

### Code Generation

Pebble compiles to C:
1. Generates type-safe C code with proper struct declarations
2. Handles type dependencies with topological sorting
3. Emits context plumbing for Pebble calling convention
4. Invokes C compiler (clang/gcc/cc) for final compilation

## Language Design Goals

- **Simplicity**: Clean syntax inspired by Go, Rust, and C
- **Safety**: Static typing with optional types and compile-time checks
- **Control**: Direct memory management with modern conveniences (defer, context)
- **Interoperability**: Seamless C FFI for systems programming
- **Modularity**: First-class module system with standard library
- **Flexibility**: Multiple build modes from freestanding to full stdlib

## Implementation Notes

- **Memory Management**: Arena allocator for compiler, user code manages memory explicitly
- **Calling Conventions**: Pebble convention injects context, C convention for FFI
- **Type System**: Structural typing with nominal type aliases
- **Error Handling**: Optionals and explicit error codes (no exceptions)
- **Compilation Speed**: Fast single-pass C generation after type checking
