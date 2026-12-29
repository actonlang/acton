# `member_types`: Member types

The documentation shows the types that the type checker gave the members of
classes, protocols, extensions and actors, also where a module function has
the same name as a member.

## `scale`(text: *str*) → *str*

Return the text as it is

## class `Box`(*object*)

A box with a value

**Attributes**

- **`value`**: *int*

### `__init__`(self, value: *int*)

### `scale`(self, factor: *int*, offset: *int* = 0) → *int*

Scale the value

## protocol `Sized`

Something with a size

### `size`: () → *int*

### `scale`(self, factor: *int*) → *int*

Scale the size

## class `Rope`(*object*)

A rope of some length

**Attributes**

- **`length`**: *int*

### `__init__`(self, length: *int*)

## extension `Rope`(*Sized*)

A rope has a size

### `size`(self) → *int*

The length of the rope

### `scale`(self, factor: *int*) → *int*

Scale the length

## actor `Counter`()

Counts in steps

**Internal attributes**

- **`count`**: *int*

### `scale`(factor: *int*)

Scale the count
