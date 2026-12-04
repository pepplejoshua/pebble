# iota

iota is the codename for the Pebble v3 rewrite.

## Statements and line breaks

iota follows [Go's newline rule](https://go.dev/ref/spec#Semicolons). At a newline or the end of the file, the lexer inserts a statement terminator after an identifier, a literal, `break`, `continue`, `return`, `)`, `]`, `}`, or the postfix operator `?` or `!`. The rule applies inside parentheses and brackets too. A statement can also end immediately before `}`.

To continue an expression, break the line after `=`, a binary operator, or an opening delimiter. A call's opening `(` stays on the same line as the expression being called. In a comma-separated list, put a comma after the last item if the closing delimiter is on the next line.

```pebble
let sum = 4 +
    5
```

```pebble
let sum = 4
    + 5 // Error. The previous line ended the declaration.
```

```pebble
let sum = add(
    1,
    2 // Error. Add a comma before the newline.
)
```

```pebble
let sum = (add
    (1, 2)) // Error. The outer parentheses do not continue the call.
```

## Expression evaluation

Evaluate operands, call arguments, and initializer entries once each, from left to right. A call evaluates the function value before its arguments. A named initializer uses the order in which its fields are written.

Short-circuit operators can skip their right operand. If evaluation panics or `?` returns from the function, skip the remaining expressions. The compiler can reorder work when it preserves the program's observable behavior.

## Local variables

Use `let` to assign a local once and `var` to allow later assignments. Every declaration gives the local an initial value. Write the type after the name or let the compiler infer it. The local has one type for its scope.

```pebble
let scale f32 = 0.25
var count i32 = 0
count = count + 1
let next = count + 1
```

This gives every local a known type and a value before its first use.

### Scope and shadowing

A local name is visible after its declaration through the end of its block. Each name can have one declaration per block. Function parameters count as declarations in the outermost block of the function body.

An inner block can declare a local with the same name as an outer local. For example, an inner `count` can read the outer `count` in its initializer. After the declaration, `count` refers to the inner local until that block ends.

## Compile-time constants

Declare `const` at module scope or inside a block. Its scope controls where the name is visible. The compiler evaluates its value before the program runs.

```pebble
const tile_width usize = 16
const tile_size usize = tile_width * tile_width

struct Tile {
    values [tile_size]f32
}
```

A constant expression can use integer literals, other constants, and built-in integer arithmetic. A run-time value or an overflow is a compile error. The compiler can use the result where a type needs a known integer, as with the array length above.

## Functions

Write each parameter type after its name. Adjacent parameters with the same type can share a type after the last name. If the function returns a value, write its result type after the parameter list. A block body uses `return` to give a value.

```pebble
fn sum_squares(x, y f32) f32 {
    return x * x + y * y
}
```

Use `=` for a single-expression body. The value of that expression is the function result.

```pebble
fn distance_squared(x1, y1, x2, y2 f32) f32 = sum_squares(
    x2 - x1,
    y2 - y1,
)
```

The commas let the argument list continue across lines. Without the comma after `y2 - y1`, the lexer inserts a terminator before `)`. The newline after `)` ends the declaration. A break immediately after `=` also works, as in the `apply` example below.

### Functions with no result

Omit the result type. Put `{` or `=` immediately after the parameter list on the same line. A block can end on its own or use a bare `return` to exit early. An expression body must produce no value.

```pebble
fn check_positive(value i32) {
    require value > 0
}

fn check_count(count i32) = check_positive(count)
```

`fn five() = 5` gives a compile error. Declare an `i32` result with `fn five() i32 = 5`.

### Function values

A declared function can be passed as a value. Write the function type as `fn` followed by the parameter types in parentheses. Add the result type if the function returns a value. The checker verifies the signature when a function is passed as an argument.

```pebble
fn square(value i32) i32 = value * value

fn apply(operation fn(i32) i32, value i32) i32 =
    operation(value)

let result = apply(square, 4)
```

Call a function value with the usual argument list. Here, `operation(value)` calls `square`, and `result` is `16`.

```pebble
fn run_check(check fn(i32), value i32) = check(value)
```

The type `fn(i32)` takes an `i32` and returns no value.

### Anonymous functions

Use `fn` without a name to write a function value in an expression. Use the usual parameter and result types, with either an expression body or a block body. An anonymous function that uses its own parameters, locals, and module declarations has the ordinary function value type.

```pebble
let inline_result = apply(fn(value i32) i32 = value * value, 4)
```

### Value requirements

Write `require condition` before the code that depends on that condition. In a checked build, evaluate the `bool` condition once when execution reaches the statement. If it is false, panic and report the source of the failed condition.

```pebble
fn percent(part, total f64) f64 {
    require total > 0.0
    return part / total * 100.0
}
```

## Modules and imports

Each source file is a module. Declarations are visible within their module by default. Use `pub` to make a declaration available to other modules.

In `geometry.peb`:

```pebble
pub fn square(x f32) f32 = x * x
```

In a file next to it:

```pebble
import "./geometry"

fn squared() f32 = geometry.square(3.0)
```

The path `./geometry` resolves to `geometry.peb` next to the importing file. Use `.` to select a public declaration.

### Package imports

A package is a named group of source files. The build supplies a folder for each dependency. In a package import, the first part of the path names the package. The rest selects a module in that folder.

```pebble
import "std/math"
import "linear/matrix"
```

`std/math` selects `math` from the standard library. `linear/matrix` selects `matrix.peb` from the `linear` dependency. If the build does not supply a named dependency, report the error at the import.

### Import names

An import uses the last part of its path as its local name. Use `as` to give it a different name.

```pebble
import "std/math"
import "linear/math" as linalg
```

Here, `math` refers to `std/math` and `linalg` refers to `linear/math`. If both imports use the same name, the compiler reports the conflict at both import lines.

### Project layout

A program can use a few `.peb` files connected by relative imports. Here, `main.peb` can import `./geometry` from the same folder.

```text
main.peb
geometry.peb
```

An organized project can put its source files under `app/`.

```text
project/
  app/
    main.peb
    geometry/
      vec.peb
  vendor/
    linear/
      matrix.peb
```

From `app/main.peb`, `import "./geometry/vec"` loads the local module. If the build supplies `vendor/linear/` under the name `linear`, `import "linear/matrix"` loads its `matrix.peb`. The build's dependency mapping determines which folders are packages.

### Import cycles

Modules in the same package can import each other. Relative imports between loose files can also form a cycle. Register each module before following its imports. Collect declarations from the loaded modules before checking function bodies.

```pebble
// geometry.peb
import "./labels"

pub struct Vec2 {
    x, y f32
}

pub fn name(value Vec2) str = labels.describe(value)
```

```pebble
// labels.peb
import "./geometry"

pub fn describe(value geometry.Vec2) str = "vector"
```

Build dependencies between packages must form a graph without cycles. Report a cycle with the packages in order and point to each dependency in it.

### Program entry point

The file selected for an executable supplies one entry function named `main`. It takes an empty parameter list. In an imported module, a function named `main` is an ordinary function.

```pebble
fn main() {
}
```

When `fn main()` returns normally, the program exits with status `0`. To supply an exit status, use an `i32` result, as in `fn main() i32 = 1`.

### Panics

When a check panics, the program reports the reason and the source location of the failed check, then exits with a nonzero status.

```pebble
fn divide(left, right i32) i32 = left / right

fn main() i32 = divide(10, 0)
```

This program reports integer division by zero at the `/` inside `divide`.

## Control flow

### Conditions

An `if` statement takes a `bool` condition. Use a comparison such as `count != 0` to test a number. Braces enclose each branch.

Check `if` and `else if` conditions in order. Run the first branch with a true condition. If all conditions are false, run the `else` branch when present.

```pebble
fn clamp(value, lower, upper f32) f32 {
    if value < lower {
        return lower
    } else if value > upper {
        return upper
    } else {
        return value
    }
}
```

Write the opening `{` on the same line as the end of the condition. Write `else` and `else if` on the same line as the preceding `}`. A newline in either position inserts a terminator.

### Boolean operators

`and` and `or` take two `bool` operands and produce a `bool`. They evaluate the left operand first. `and` skips the right operand when the left operand is false. `or` skips it when the left operand is true.

`not` reverses a `bool`. Comparisons group first, then `not`, then `and`, then `or`. For example, `not x == y` means `not (x == y)`. Use parentheses to change the grouping.

```pebble
fn quotient_above_two(value, divisor u64) bool =
    divisor != 0 and value / divisor > 2
```

### For loops

Use `for i in start..end` to visit an ascending range of integers. Evaluate the bounds once, from left to right, before the first iteration. The range includes `start` and excludes `end`. If `start >= end`, the body runs zero times.

Each iteration gives `i` a fresh `let` binding. The range `0..length` visits exactly the valid indices of an array with `length` elements.

```pebble
fn sum_below(end i64) i64 {
    var sum i64 = 0
    for i in 0..end {
        sum = sum + i
    }
    return sum
}
```

### While loops

Use `while condition { ... }` to repeat a block while a `bool` condition is true. Evaluate the condition before each iteration. If the first check is false, the body runs zero times. Use `while true` for a loop that ends with `break` or `return`.

### Loop control

`break` exits the innermost loop. `continue` skips the rest of its current iteration. In a `while` loop, `continue` checks the condition again. In a `for` loop, it advances to the next item. Both statements require an enclosing loop in the same function.

## Numbers

### Literals and conversions

- A numeric literal takes its type from the destination in an assignment, call, or return. In arithmetic, the type of the other operand takes priority if that operand already has a type. A floating-point literal rounds directly to its selected type.
- If no use supplies a type, integer literals default to `i32` and floating-point literals default to `f64`. If an integer value is out of range for the selected type, report a compile error at the literal.
- Built-in arithmetic requires operands of the same numeric type. Convert an already typed operand explicitly to do arithmetic at a different width.
- When the destination type is known, widen integers implicitly if the destination can represent every value of the source type. Apply the same rule from `f32` to `f64`.
- Require an explicit conversion for narrowing and for conversions between integers and floats. A checked conversion reports a range error when the value is out of range.

```pebble
let sample u8 = 250
let total i32 = sample
let next i64 = total + 1
```

The first conversion preserves every `u8` value. In the last line, `1` takes the type of `total`. The addition uses `i32`, then the result widens to `i64`. The type of the destination cannot change the width of that addition.

```pebble
let left i32 = 5
let right i64 = 10
let sum = left + right // Error. Convert left to i64 to add at that width.
```

```pebble
let count = 32                   // Defaults to i32.
let rate = 0.01                  // Defaults to f64.
let samples i64 = 2_147_483_648   // The annotation selects i64.
let total = 2_147_483_648         // Error. The literal is too large for i32.
```

### Explicit numeric conversions

Use the destination type as the name of the conversion. This lets you choose the width of an operation before it runs.

```pebble
fn add(count i32, total i64) i64 = i64(count) + total
fn to_byte(value i64) u8 = u8(value)
```

With checks enabled, conversion panics at the call if the value is outside the destination's range. `to_byte(255)` returns `255`. `to_byte(256)` and `to_byte(-1)` panic.

Converting an integer to a float rounds to the nearest value of the destination type, with ties rounding to even. For example, converting `16_777_217` to `f32` gives `16_777_216.0`.

Converting a float to an integer truncates toward zero before checking the resulting integer's range. For example, converting `-3.9` to `i32` gives `-3`, and converting `-0.9` to `u8` gives `0`. With checks enabled, NaN, either infinity, and an out-of-range result cause a panic at the conversion.

### Numeric inference inside a function

If a local starts with a numeric literal and has no known type, choose its type after examining later uses in the same function.

```pebble
let count = 1
let next = count + 1
let limit i64 = 10
let total = next + limit
```

The final addition fixes `next` as `i64`. The earlier addition gives `count` and both `1` literals the same type. Each local has that type from its declaration.

Collect same-type links from built-in arithmetic before the final type check. An exact type required by arithmetic takes priority over a destination that can accept a wider value. When there is no exact requirement, a known destination can supply the type. Use the numeric default when there is no type information. If two uses require different types in the same group, report both uses.

### Integer overflow

By default, integer arithmetic checks that its result fits the type of the operation. If the check fails, the program panics at the operator.

```pebble
fn increment(count u8) u8 = count + 1
```

`increment(254)` returns `255`. `increment(255)` panics at the addition because `256` is outside the `u8` range.

### Integer division and remainder

Integer `/` rounds the quotient toward zero. `%` gives the remainder from the same division. For example, `-7 / 3` gives `-2` and `-7 % 3` gives `-1`.

With checks enabled, both operators panic if the divisor is zero or the quotient is outside the operation's type. For example, dividing the smallest `i32` by `-1` overflows. `%` panics for that pair too.

### Integer bit operations

`&`, `|`, `^`, `~`, `<<`, and `>>` are reserved for built-in integer operations. Bitwise AND (`&`), OR (`|`), and XOR (`^`) take two operands of the same integer type and return that type. Prefix `~` flips every bit and keeps the operand type.

Shifts take a `usize` count and return the type of the left operand. Left shifts fill with zeros. Right shifts fill with zeros for unsigned integers and with copies of the sign bit for signed integers. A shift discards the bits that leave the operand width.

In checked mode, a count at least as large as the operand width causes a panic at the shift. For a `u8` with value `128`, shifting left by one gives `0`. Shifting left by eight panics.

### Floating-point arithmetic

`f32` uses the IEEE 754 binary32 format. `f64` uses binary64. Basic arithmetic follows the default IEEE rules and rounds each operation to the nearest value of its type, with ties rounding to even. In `a * b + c`, the multiplication rounds before the addition. [IEEE 754-2019](https://standards.ieee.org/ieee/754/6210/)

`1.0 / 0.0` produces positive infinity. `0.0 / 0.0` produces NaN. Comparisons with NaN are false except for `!=`. Arithmetic can produce different NaN bit patterns permitted by the standard.

## Structs

A `struct` declares a named type with named fields. Write each field type after its name. Adjacent fields can share a type after the last name.

When a module can use a struct type, it can read every field and supply every field in an initializer. For example, `pub struct Vec2` makes both `x` and `y` available to other modules.

```pebble
pub struct Vec2 {
    x, y f32
}

let position = Vec2(x = 3.0, y = 4.0)
let horizontal = position.x
```

In `Name(...)`, a first entry that starts with `field =` tells the parser to read a struct initializer. Function calls use positional arguments. The checker verifies that the initializer names a struct type and supplies each field exactly once. Read a field with `.`.

## Tuples

A tuple holds a fixed number of values in order. Each position has its own type. Write the types in order, as in `(i64, f32)`. A function can return a tuple as one value.

```pebble
fn defaults() (i64, f32) = (32, 0.01)

let settings = defaults()
let batch_size = settings.0
let learning_rate = settings.1
```

Read a tuple position with `.0`, `.1`, and so on. The position must be known at compile time so the checker can find its type. The checker rejects a position outside the tuple.

A comma forms a tuple. `(x)` groups an expression. `(x,)` forms a tuple with one element.

## Enums

An `enum` defines a named type with a fixed set of cases. Each value has one case and the data for that case.

```pebble
enum ParseError {
    Empty
    InvalidDigit(index usize)
    InvalidRange(usize, usize)
}

let empty = ParseError.Empty
let digit = ParseError.InvalidDigit(index = 2)
let range = ParseError.InvalidRange(3, 8)
```

Use parentheses for both payload forms. Declare named fields as `name Type` and supply them as `name = value`, as in a struct initializer. For tuple data, declare the types and supply the values in order. A case with no data uses its name alone. All three values above have type `ParseError`.

### Matching

`match` evaluates its input once and runs the arm for the selected case. Cover every case. The checker names any missing case in the error. Bind named data by field name and tuple data by position. Use `_` to ignore a field.

```pebble
fn error_column(error ParseError) usize = match error {
    ParseError.Empty => 0
    ParseError.InvalidDigit(index = position) => {
        let column = position + 1
        column
    }
    ParseError.InvalidRange(start, _) => start + 1
}
```

An arm after `=>` can be an expression or a block. The final expression of a block supplies its value even if a newline comes before `}`. A `return` exits the enclosing function. In a match that produces a value, each arm that finishes must produce a value compatible with the match result type.

In a standalone `match` statement, each arm that finishes produces no value.

```pebble
var invalid_digits i64 = 0
match digit {
    ParseError.Empty => {}
    ParseError.InvalidDigit(index = _) => {
        invalid_digits = invalid_digits + 1
    }
    ParseError.InvalidRange(_, _) => {}
}
```

## Generics

### Generic data types

Declare type parameters in brackets after the name of a `struct` or `enum`. When writing a type, give the type arguments in declaration order.

```pebble
struct Pair[T, U] {
    first T
    second U
}

let entry Pair[i64, f32] = Pair(first = 32, second = 0.25)
```

The expected type supplies the type arguments to a constructor. An annotated declaration, a declared return type, or a known parameter type can supply them. Here, `first` takes an `i64` and `second` takes an `f32`. If the constructor has no known expected type, the checker asks for an annotation.

### Generic functions

Declare a function's type parameters in brackets after its name. At a call, `@[...]` supplies explicit type arguments in declaration order.

```pebble
fn identity[T](value T) T = value

let count = identity@[i32](42)
let same = identity(count)
let other i32 = identity(7)
```

For a call without explicit type arguments, infer type parameters from known argument types first. The expected result type can fill in any type parameters that remain open. Then apply the usual conversions to the arguments and result. If a type parameter remains unknown, the checker asks for a type argument or annotation.

The `@` introduces a type argument list. A plain `[` after a value starts indexing or slicing.

## Direct methods

Use `impl Type` at module scope in the file that declares `Type`. It can appear before or after the type declaration. The checker collects the methods before it checks calls. Each type can define a method name once.

```pebble
impl Vec2 {
    fn scaled(value Vec2, factor f32) Vec2 =
        Vec2(x = value.x * factor, y = value.y * factor)
}

let v = Vec2(x = 3.0, y = 4.0)
let doubled = v.scaled(2.0)
```

A dot call passes the value before the dot as the first argument. Here, `v` supplies `value` and `2.0` supplies `factor`.

## Traits

A `trait` lists the function signatures a type must provide. `Self` stands for the type that implements the trait.
If a trait method returns no value, end its signature after the parameter list.

```pebble
trait LengthSquared {
    fn length_squared(value Self) f32
}

impl LengthSquared for Vec2 {
    fn length_squared(value Vec2) f32 =
        value.x * value.x + value.y * value.y
}
```

An `impl` declares membership explicitly. Define each required function in the `impl` body with the usual `fn` syntax. Its body can contain the implementation or call an existing function. The checker verifies that each definition matches the corresponding signature with `Self` set to the implementing type.

### Where implementations can live

Write `impl Trait for Type` at module scope in the file that defines the trait or the type. Each concrete type can have one implementation of a trait. A generic type belongs to the file that declares its name. Multiplication and division use both operand types to select the implementation.

Define the trait in `labels.peb`:

```pebble
// labels.peb
pub trait HasLabel {
    fn label(value Self) str
}
```

`geometry.peb` can implement that trait for its own `Vec2`:

```pebble
// geometry.peb
import "./labels"

pub struct Vec2 {
    x, y f32
}

impl labels.HasLabel for Vec2 {
    fn label(value Vec2) str = "vector"
}
```

`app.peb` can define its own trait for `geometry.Vec2`:

```pebble
// app.peb
import "./geometry"

trait HasX {
    fn get_x(value Self) f32
}

impl HasX for geometry.Vec2 {
    fn get_x(value geometry.Vec2) f32 = value.x
}
```

In `app.peb`, this declaration gives a compile error because that file defines neither the trait nor the type. The error applies even if `Vec2` has no implementation of `HasLabel` yet.

```pebble
// app.peb
import "./geometry"
import "./labels"

impl labels.HasLabel for geometry.Vec2 {
    fn label(value geometry.Vec2) str = "position"
}
```

### Trait parameters

A parameter with a trait type accepts any concrete type that implements that trait. Inside the function, use the operations declared by the trait. The compiler selects the implementation for the concrete type at compile time.

```pebble
fn squared_length(value LengthSquared) f32 = value.length_squared()
```

One signature can mix concrete types, named type parameters, and trait parameters. Two parameters of the same trait can accept different concrete types. A named type parameter used in several positions requires the same concrete type in each position.

### Combining traits

Use `+` to require multiple traits on one parameter. Use `trait Name = ...` to name a combination.

```pebble
trait HasArea {
    fn area(value Self) f32
}

trait ShapeMetrics = LengthSquared + HasArea

fn measure(value LengthSquared + HasArea) (f32, f32) =
    (value.length_squared(), value.area())
```

`value ShapeMetrics` makes the same requirements as the inline form. The checker checks each component trait against its own `impl`. Inside the function, operations from all component traits are available.

When two traits declare a method with the same name, use `Trait.method(value)` to select one. Pass the value as the first argument.

```pebble
trait PixelWidth {
    fn width(value Self) usize
}

trait ByteWidth {
    fn width(value Self) usize
}

fn widths(row PixelWidth + ByteWidth) (usize, usize) =
    (PixelWidth.width(row), ByteWidth.width(row))
```

An unqualified `row.width()` gives a compile error here. The checker names both traits.

### Constraining a named type parameter

Write `T LengthSquared` in a function's type parameter list to require `T` to implement `LengthSquared`. Use `T` in each position that must have the same concrete type.

```pebble
fn longer[T LengthSquared](left, right T) T {
    if left.length_squared() >= right.length_squared() { return left }
    return right
}
```

With two `Vec2` arguments, the result is a `Vec2`. A `Vec2` and a `Vec3` can both implement `LengthSquared`, but they cannot satisfy the same `T` in one call. Use separate trait parameters when the arguments can have different concrete types.

The result type must resolve to a concrete type at each call. The checker rejects a trait by itself as a return type.

### Implementing traits for generic types

Write the type parameters and their requirements in brackets after `impl`. The checker gets the type arguments from the concrete type after `for` and checks the requirements. The implementation body can use the operations those requirements provide.

```pebble
impl[T Equal, U Equal] Equal for Pair[T, U] {
    fn equal(left, right Pair[T, U]) bool =
        left.first == right.first and left.second == right.second
}
```

This implementation applies to a `Pair` when both field types implement `Equal`. The checker compares the types after `for` when it checks for overlap. A separate `Equal` implementation for `Pair[Vec2, Vec2]` overlaps this one and gives a compile error.

### Operator overloading

Each overloadable operator uses a specific trait. An explicit `impl` defines the operation for the type. The checker selects that implementation at compile time.

#### Equality

For `==`, both operands have the same type. The checker uses the type's `Equal` implementation. `!=` reverses the result of the same comparison. Primitive numbers use their built-in comparisons.

```pebble
trait Equal {
    fn equal(left, right Self) bool
}

impl Equal for Vec2 {
    fn equal(left, right Vec2) bool =
        left.x == right.x and left.y == right.y
}
```

An `Equal` implementation can target a concrete struct, enum, tuple, or array type. Only the module that defines `Equal` can write a direct implementation for an unnamed array or tuple. For example, this implementation belongs in that module. The same block in `app.peb` gives a compile error.

```pebble
impl Equal for [3]f32 {
    fn equal(left, right [3]f32) bool =
        left[0] == right[0] and
        left[1] == right[1] and
        left[2] == right[2]
}
```

`app.peb` can define a named type around the array and implement `Equal` for that type:

```pebble
struct Rgb {
    channels [3]f32
}

impl Equal for Rgb {
    fn equal(left, right Rgb) bool =
        left.channels[0] == right.channels[0] and
        left.channels[1] == right.channels[1] and
        left.channels[2] == right.channels[2]
}
```

If the type lacks an implementation, report the error at the operator.

#### Ordering

`<`, `<=`, `>`, and `>=` use the `Compare` trait for two operands of the same type. The implementation returns an `Ordering`. Each operator tests that outcome and produces a `bool`.

```pebble
enum Ordering {
    Less
    Equal
    Greater
    Unordered
}

trait Compare {
    fn compare(left, right Self) Ordering
}

struct Reading {
    value f64
}

impl Compare for Reading {
    fn compare(left, right Reading) Ordering {
        if left.value < right.value { return Ordering.Less }
        if left.value > right.value { return Ordering.Greater }
        if left.value == right.value { return Ordering.Equal }
        return Ordering.Unordered
    }
}
```

If either `Reading` contains NaN, `compare` returns `Ordering.Unordered`.

| Outcome | Operators that return `true` |
| --- | --- |
| `Less` | `<`, `<=` |
| `Equal` | `<=`, `>=` |
| `Greater` | `>`, `>=` |
| `Unordered` | None |

#### Addition, subtraction, and remainder

The `Add`, `Subtract`, and `Remainder` traits define `+`, binary `-`, and `%`. Both operands and the result have the same type. Built-in numeric operations follow the rules in [Numbers](#numbers).

```pebble
trait Add {
    fn add(left, right Self) Self
}

impl Add for Vec2 {
    fn add(left, right Vec2) Vec2 =
        Vec2(x = left.x + right.x, y = left.y + right.y)
}
```

#### Multiplication and division

`Multiply` defines `*`, and `Divide` defines `/`. Each trait specifies the right operand type and the result type. The type after `for` supplies the left operand type. For each operator, the checker selects at most one implementation for each ordered pair of concrete operand types. That implementation fixes the result type. The implementation can live in the file that defines the trait or in the file that defines either operand type.

```pebble
trait Multiply[R, Out] {
    fn multiply(left Self, right R) Out
}

impl Multiply[f32, Vec2] for Vec2 {
    fn multiply(left Vec2, right f32) Vec2 =
        Vec2(x = left.x * right, y = left.y * right)
}

impl Multiply[Vec2, Vec2] for f32 {
    fn multiply(left f32, right Vec2) Vec2 =
        Vec2(x = left * right.x, y = left * right.y)
}

fn scale(value Vec2, factor f32) Vec2 = value * factor
fn scale_left(value Vec2, factor f32) Vec2 = factor * value
```

These are separate implementations for `Vec2 * f32` and `f32 * Vec2`. Both can live in the file that defines `Vec2`. Both return `Vec2`.

#### Negation

Prefix `-` negates a signed integer or float and keeps its type. It groups before multiplication. In checked mode, negating the smallest value of a signed integer type panics because the positive result is out of range.

A custom type can implement `Negate` to define prefix `-`. The result has the same type as the operand. For example, `-v` can return a `Vec2` with the sign of each component reversed.

## Results and optional values

### Result

`Result[T, E]` is a built-in enum. `Result.Ok` carries a success value of type `T`. `Result.Err` carries an error of type `E`.

Use postfix `?` on a `Result` expression to get its success value or return its error from the enclosing function. The enclosing function must return a `Result` with the same error type. Its success type can differ. Use `match` to handle an error within the function.

```pebble
enum ScoreError {
    Negative
}

fn checked_score(score i64) Result[i64, ScoreError] {
    if score < 0 { return Result.Err(ScoreError.Negative) }
    return Result.Ok(score)
}

fn passed(score i64) Result[bool, ScoreError] {
    let value = checked_score(score)?
    return Result.Ok(value >= 50)
}
```

### Option

`Option[T]` is a built-in enum. `Option.Some` carries a value of type `T`. `Option.None` represents an absent value.

Postfix `!` unwraps an `Option`. It gives the value inside `Some` and panics at the unwrap expression if the option is `None`. Use `match` to handle absence in the current function.

```pebble
let count Option[i64] = Option.Some(7)
let value = count!
```

## Arrays and slices

### Fixed-size arrays

`[N]T` is a fixed-size array of `N` elements of type `T`. The length is part of the type. The array stores its elements next to each other in index order.

An array literal supplies exactly `N` elements. The array's element type gives each numeric literal its type.

```pebble
fn sum3(values [3]f32) f32 {
    var total f32 = 0.0
    for i in 0..values.len {
        total = total + values[i]
    }
    return total
}

let values [3]f32 = [1.0, 2.0, 3.0]
let total = sum3(values)
```

`.len` is known at compile time and has type `usize`. A `usize` is an unsigned integer with the same width as a pointer on the target.

Indices start at zero. The compiler rejects a known out-of-range index. For a run-time index, check the bounds before accessing the array. Stop with a bounds error if the check fails.

### Slices

`[]T` is a read-only view of consecutive elements of type `T`. A slice stores an address and a length. It borrows the source storage, which must remain valid for every use of the slice.

`values[start..end]` includes `start` and excludes `end`. Check that `start` is at least zero, `start` is at most `end`, and `end` is at most `values.len`. Slice indices start at zero and use the slice's own length for bounds checks.

When a parameter expects `[]T`, an array of element type `T` supplies a slice of the entire array. The implicit borrow follows the same lifetime rules as an explicit slice.

```pebble
fn sum(values []f32) f32 {
    var total f32 = 0.0
    for i in 0..values.len {
        total = total + values[i]
    }
    return total
}

let samples [4]f32 = [1.0, 2.0, 3.0, 4.0]
let all = sum(samples)
let middle = sum(samples[1..3])
```

## Strings

`str` holds valid UTF-8 text. Use double quotes for string literals. Validate raw bytes before converting them to `str`. [UTF-8 standard](https://www.rfc-editor.org/rfc/rfc3629.html)

```pebble
let label str = "café"
let size = label.byte_len
```

`.byte_len` gives the number of bytes as a `usize`. In this example, `size` is `5` because `é` occupies two bytes.

## C interoperability

Use `extern "C" fn` to declare a function supplied by C code. The declaration must match the C signature. The checker uses that declaration to check calls. The backend follows the platform's C calling convention.

```pebble
extern "C" fn score(name cstring) u32
extern "C" fn reset_score()

fn example() u32 = score("sample")
```

The build can compile a local C source file to an object file and link it with the object file that iota emits. The C compiler reads any headers the C source includes. The same link step can use a prebuilt library.

The first version supports integer and float parameters and results, and `cstring` parameters. For a C function that returns `void`, omit the result type in the iota declaration, as in `reset_score`.

A `cstring` points to bytes that end with a zero byte. A string literal can take type `cstring`, as in the call to `score`. The compiler appends the zero byte. A run-time `str` requires an explicit conversion to zero-terminated storage.

## Deferred memory model

Use these cases to define the memory rules. Add cases as design and implementation expose new ones.

- **Values and storage.** Define what a read, write, copy, move, or borrow does for each type. Include arrays, structs, tuples, enum payloads, and fields that hold views. Explain which operations need an address and when two values can reach the same storage.
- **Views of local storage.** Follow a slice returned from a local array and a `str` view into local or temporary storage. Define what changes when the source moves, the program replaces its storage, or its lifetime ends. Include the case where the old bytes still exist.
- **Closure captures.** Follow a closure that reads or writes a local, then escapes the local's scope. Define which captures copy, move, or borrow and who owns the captured storage.
- **C string conversion.** Follow a `str` converted for a C call. Define who owns the zero-terminated storage, when it can be released, and what must happen if C keeps its address after the call.
