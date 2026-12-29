# `final_decls`: Final declarations

The documentation marks the classes and actors that no class or actor can
derive from with @final.

## @final class `Point`(*object*)

A point in the plane

**Attributes**

- **`x`**: *int*
- **`y`**: *int*

### `__init__`(self, x: *int*, y: *int*)

## class `Shape`(*object*)

A shape that other classes can derive from

### `__init__`(self)

## @final actor `Counter`(start: *int*)

A counter

**Internal attributes**

- **`count`**: *int*

### `increment`() → *int*

Add one to the count and return it
