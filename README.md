# zeus

## Compiler

The compiler is based on llvm and will generate a native binary for the target platform.
For now only `linux-x86-64` and `win64` are supported.

# Usage

## Executing the compiler

The compiler will generate a native executable based on the program name defined in the program unit.

```sh
zeus examples/helloworld.zeus
```

## Compiling and running the program

```sh
zeus --run testfiles/hello.zeus
```


# Examples

## Hello World

```rust
fn main() : i32 {
    println("Hello, World!");
    return 0;
}
```

## Functions

```rust
fn min(a : i32, b : i32) : i32 {
    if a < b {
        return a;
    } else {
        return b;
    }
}
```

## Variables

```rust
fn main() : i32 {
    let x : i32 = 10;
    let y : i32 = 20;
    let z : i32 = x + y;
    println("The sum value is: ");
    println(z);
    return 0;
} 
``` 

## Control Flow

```rust
fn main() : i32 {
    let mut i : i32 = 0;
    while i < 10 {
        println(i);
        i = i + 1;
    }
    return 0;   
}
```

## Structures
The language supports structures with private and public member fields. Structures can have static member functions and functions bound to an instance.
```rust
struct Vector3 {
    pub x : i32,
    pub y : i32,
    pub z : i32
    
    pub fn zero() {
        return Vector3 {
            .x: 0,
            .y: 0,
            .z: 0
        };
    }
    // member functions
    pub fn plus(self : &Vector3, other: &Vector3) : Vector3 {
        return Vector3 {
            .x: self.x + other.x,
            .y: self.y + other.y,
            .z: self.z + other.z,
        };
    }
}

fn main() : i32 {
    let zero_vec = Vector3::zero();
    let test = Vector3 {.x: 1,.y:2,.z:-1};
    let result = zero_vec.plus(test);
}
```


## Union-Types
```rust
union MyUnion {
    Pair(i32,float),
    Structured{a : i32, b: i64},
    Other
}

fn main() : i32 {
    let value = MyUnion::Structured{.a:12,b:33};
    
    match value {
        MyUnion::Pair(l,r) => {
            println(l);
            println(r);
        },
        MyUnion::Structured{a,b} => {
            println(a);
            println(b);
        }
    };
} 

```
