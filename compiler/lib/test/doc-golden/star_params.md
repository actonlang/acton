# `star_params`: Star parameters

The documentation shows the * and ** parameters of functions, actors and
methods, and the types of the parameters before them.



## `total`[A](base: *int*, **extra) → *int*

Return the base, whatever the extra keywords


## `first`[A](*items) → *int*

Return zero, whatever the items


## `head`[A,B](first: *A*, *rest) → *A*

Return the first argument, whatever the rest


## `scale`[A](factor: *int*, *values) → *int*

Return the factor, whatever the values


## *class* `Settings`(object)

Settings that take new values by keyword

**Methods:**

- `__init__`(self)
- `update`(self, **values)

  Take new values by keyword
- `bump`(self, step: *int*, *more) → *int*

  Return the step, whatever more there is
- `pair`(first: *int*, second: *int* = 1, *rest) → *int*

  Add the first two


## *actor* `Logger`(**tags)

A logger with tags