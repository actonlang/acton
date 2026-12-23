# Sets

Sets store unique values. Use them when you care about membership or
deduplication more than order.

<div class="beginner-content">
<p>A set is like a bag of distinct items. Adding the same value twice
does not create a duplicate. If you only need to know whether something
is present, a set usually fits better than a list.</p>
</div>

## Creating sets

```python
tags = {"docs", "guide", "acton"}
empty_tags: set[str] = set()
```

Use `{...}` for a non-empty set. Use `set()` for an empty one, because
`{}` means an empty dictionary.

## Checking and updating

```python
tags = {"docs", "guide"}

print("docs" in tags)
print("api" not in tags)

tags.add("api")
tags.add("docs")
tags.discard("guide")
tags.update({"reference", "tutorial"})

print(tags)
print(len(tags))
```

`add()` inserts one value. `discard()` removes a value if it is present
and does nothing if it is not. `update()` adds values from another set
or any iterable of values.

## Removing values

```python
tags = {"docs", "guide", "acton"}

print(tags.pop())
print(tags)
```

`pop()` removes and returns one element. On an empty set it raises an
exception, so check before calling it if the set may be empty.

## Set operators

```python
a = {1, 2, 3}
b = {3, 4}

print(a | b)    # union
print(a & b)    # intersection
print(a - b)    # difference
print(a ^ b)    # symmetric difference
```

These operators return a new set and do not change their operands.

The augmented forms `|=`, `&=`, `-=` and `^=` change the set on the left
in place, as in Python. Every name that refers to that set sees the change:

```python
seen = {"docs"}
alias = seen
seen |= {"api", "guide"}
seen -= {"docs"}
print(sorted(alias))    # ['api', 'guide']
```

An in-place operation walks the right operand, or the smaller of the two
sets for `&=` and `-=`. Its cost does not grow with the size of the set that
it changes. On an `iset`, the augmented forms make a new `iset`.

## Iteration and order

```python
tags = {"docs", "guide", "acton"}

for tag in tags:
    print(tag)

print(sorted(tags))
```

Sets do not preserve order. Do not rely on the printed order when the
exact sequence matters. If you need stable display order, sort the set
first.

## Set comprehensions

```python
words = ["hello", "world", "hello", "acton"]
unique_words = {word for word in words}
long_words = {word.upper() for word in words if len(word) > 4}
remainder_classes = {n % 3 for n in range(10)}
```

Set comprehensions are a compact way to build a set while automatically
removing duplicates.

## Immutable sets

An `iset` is a set that never changes. Use one to share a set, for example with
other actors, to keep an old version while you make a new one, or as a
dictionary key or an element of another set. `freeze(s)` converts a `set` to an
`iset` in place, and `iset(items)` makes one from any iterable:

```python
tags = {"docs", "guide"}
tags.add("api")
frozen = freeze(tags)
copied = iset(["api", "docs", "guide"])
print(frozen == copied)    # True
```

`freeze()` takes constant time: it changes the object's class and keeps the
elements where they are. After calling it, use only the returned `iset`. The
original set and any aliases must no longer be used. The compiler does not yet
enforce this. Use `iset(tags)` to keep a mutable set as well, and `set(frozen)`
to make a new one.

An `iset` has no methods that change it. The operators return a new `iset` and
leave their operands as they were:

```python
tags = iset(["docs", "guide"])

more = tags | iset(["api"])      # add api
fewer = tags - iset(["docs"])    # remove docs
print("api" in more, "docs" in fewer)    # True False
print(len(tags))                         # 2
```

`|=`, `-=`, `&=` and `^=` give the variable a new `iset`. An `iset` that others
hold stays as it is:

```python
latest = tags
latest |= iset(["api"])
latest -= iset(["guide"])
print(latest == iset(["api", "docs"]))    # True
print(len(tags))                          # 2
```

These stay fast for large sets, because the new `iset` shares most of its
storage with the old one. To make many changes at once, collect them in a set
and freeze it:

```python
new_tags: set[str] = set()
for name in ["api", "cli", "tutorial"]:
    new_tags.add(name)
all_tags = tags | freeze(new_tags)
```

Equal isets have equal hashes, whatever operations made them.

<div class="advanced-content">
<p>An <code>iset</code> made by <code>freeze()</code> or <code>iset()</code> is
one hash table, and reading it costs what reading a <code>set</code> does.
Changing a few elements of one with more than 16 keeps that table and records
the changes beside it, in a tree with 32 children per node. The changes of the
result are recorded in the same way, until there are more than a quarter as many
as the table has elements. The next <code>iset</code> then gets a table of its
own. So a long series of small changes costs little per change, but one in the
series can take the time of a copy.</p>
<p>A lookup in an <code>iset</code> with recorded changes is slower than in a
table, and it keeps the elements that were removed in memory for as long as the
table is in use. <code>iset(s)</code> of such an <code>iset</code> copies the
elements into a table of their own, without hashing them again. It ends both.
<code>hash(s)</code> visits every element.</p>
</div>
