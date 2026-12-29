# `star_params`: Star parameters

The documentation shows the * and ** parameters of functions, actors and
methods, and the types of the parameters before them. A type variable that
only the row of a * or ** parameter has is not listed among the generics.

## `total`(base: *int*, \*\*extra) → *int*

Return the base, whatever the extra keywords

## `first`(\*items) → *int*

Return zero, whatever the items

## `head`\[*A*\](first: *A*, \*rest) → *A*

Return the first argument, whatever the rest

## `scale`(factor: *int*, \*values) → *int*

Return the factor, whatever the values

## `spread`\[*B*\](f: (\*args) → *B*, \*args) → *B*

Call f with the arguments

## `count`\[*A*(*Iterable*\[*D*\]), *C*(*Number*), *D*\](items: *A*, \*more) → *C*

Count the items, whatever more there is

## `keyed`\[*A*, *B*\](base: *A*, \*\*extra) → (*A*, (*B*))

Return the base and the extra keywords

## class `Settings`(*object*)

Settings that take new values by keyword

### `__init__`(self)

### `update`(self, \*\*values)

Take new values by keyword

### `bump`(self, step: *int*, \*more) → *int*

Return the step, whatever more there is

### `pair`(first: *int*, second: *int* = 1, \*rest) → *int*

Add the first two

## actor `Logger`(\*\*tags)

A logger with tags
