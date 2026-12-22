# Dictionaries

Dictionaries map keys to values. They keep insertion order, so when you
iterate over a dictionary you get keys back in the order they were first
added.

<div class="beginner-content">
<p>Use a dictionary when you want to look something up by name, id, or
some other key. If you keep searching through a list for a matching
value, a dictionary is often the better shape.</p>
</div>

## Creating dictionaries

```python
counts = {"apples": 2, "bananas": 4}
empty_counts: dict[str, int] = {}
```

The key type and value type are fixed for a given dictionary. When a
dictionary is empty, give it a type if the surrounding code does not
make that obvious.

## Looking up values

```python
counts = {"apples": 2, "bananas": 4}

print(counts["apples"])
print(counts.get("pears"))
print(counts.get_def("pears", 0))
print("apples" in counts)
print(len(counts))
```

Direct indexing says the key must already exist. `get()` returns `None`
when a key is missing. `get_def()` lets you provide a default value
instead of handling `None` later.

<div class="advanced-content">
<p>`None` is a real value, so `get()` is best when missing keys are
normal and uninteresting. If `None` means something in your data,
`get_def()` or an explicit membership test is clearer.</p>
</div>

## Updating entries

```python
counts = {"apples": 2, "bananas": 4}

counts["bananas"] = 5
counts["pears"] = 1
del counts["apples"]

print(counts)
```

Assigning to a key adds it if it is new or replaces the old value if it
already exists.

## Removing entries

`del counts[key]` removes the key if it exists. If the key is missing,
it does nothing, so there is no need to check membership before deleting.

```python
counts = {"apples": 2, "bananas": 4, "pears": 1}

print(counts.pop("bananas"))
print(counts.pop_def("missing", 0))
print(counts.popitem())
```

`pop()` removes a key and returns its value. `pop_def()` does the same
thing with a fallback when the key is absent. `popitem()` removes and
returns one key/value pair.

## Iterating over dictionaries

```python
counts = {"apples": 2, "bananas": 4, "pears": 1}

for key in counts:
    print(key)

for key, value in counts.items():
    print(key, value)

print(list(counts.keys()))
print(list(counts.values()))
print(list(counts.items()))
```

Iterating over a dictionary yields keys. Use `items()` when you need
both the key and the value.

## Updating from other data

```python
counts = {"apples": 2}
more_counts = {"bananas": 4, "pears": 1}

counts.update(more_counts.items())
counts.setdefault("apples", 0)
counts.setdefault("grapes", 3)
```

`update()` merges entries from another iterable of key/value pairs.
`setdefault()` is useful when you want to add a missing key only once
and keep the existing value otherwise.

## Dictionary comprehensions

```python
words = ["hello", "world", "acton"]
lengths = {word: len(word) for word in words}
filtered = {word: len(word) for word in words if len(word) > 4}
indexed = {i: word for (i, word) in enumerate(words)}
```

Dictionary comprehensions are the concise way to build a dictionary
from an iterable. They are useful when the new keys and values come
from the old data directly.

## Immutable dictionaries

An `idict` is a dictionary that never changes. Use one to share a mapping, for
example with other actors, or to keep an old version while you make a new one.
`freeze(d)` converts a `dict` to an `idict` in place, and `idict(pairs)` makes
one from any iterable of key/value pairs:

```python
counts = {"apples": 2}
counts["bananas"] = 4
frozen = freeze(counts)
copied = idict([("apples", 2), ("bananas", 4)])
print(frozen == copied)    # True
```

`freeze()` takes constant time: it changes the object's class and keeps the
entries where they are. After calling it, use only the returned `idict`. The
original dictionary and any aliases must no longer be used. The compiler does
not yet enforce this. Use `idict(d.items())` to keep a mutable dictionary as
well, and `dict(frozen.items())` to make a new one.

An `idict` has no methods that change it. The operators return a new `idict`
and leave their operands as they were:

```python
fruit = idict([("apples", 2), ("bananas", 4)])

more = fruit | idict([("pears", 1)])          # add pears
changed = fruit | idict([("apples", 3)])      # replace the value of apples
fewer = fruit - idict([("apples", 0)])        # delete apples
common = fruit & idict([("bananas", 0)])      # keep only bananas
print(fruit)                                  # idict({'apples':2, 'bananas':4})
```

`a | b` has the keys of both, and takes the value from `b` where both have the
key. `a - b` has the entries of `a` whose key is not in `b`, and `a & b` those
whose key is. `a ^ b` has the entries whose key is in only one of them. `-`, `&`
and `^` look at the keys of `b` and never compare values, so any value will do
in a key that is to be deleted.

A key whose value is replaced keeps its place in the order, and new keys come
last, as in a dictionary. `|=`, `-=`, `&=` and `^=` give the variable a new
`idict`. An `idict` that others hold stays as it is:

```python
latest = fruit
latest |= idict([("pears", 1)])
latest -= idict([("bananas", 0)])
print(latest)    # idict({'apples':2, 'pears':1})
print(fruit)     # idict({'apples':2, 'bananas':4})
```

These stay fast for large mappings, because the new `idict` shares most of its
storage with the old one. To make many changes at once, collect them in a
dictionary and freeze it:

```python
updates: dict[str, int] = {}
for name in ["kiwis", "limes", "pears"]:
    updates[name] = 1
stocked = fruit | freeze(updates)
```

<div class="advanced-content">
<p>An <code>idict</code> made by <code>freeze()</code> or <code>idict()</code>
is one hash table, and reading it costs what reading a <code>dict</code> does.
Changing a few entries of one with more than 16 keeps that table and records the
changes beside it, in a tree with 32 children per node. The changes of the
result are recorded in the same way, until there are more than a quarter as many
as the table has entries. The next <code>idict</code> then gets a table of its
own. So a long series of small changes costs little per change, but one in the
series can take the time of a copy.</p>
<p>A lookup in an <code>idict</code> with recorded changes is slower than in a
table, and it keeps the values that were replaced or deleted in memory for as
long as the table is in use. <code>idict(d.items())</code> copies the entries
into a table of their own, without hashing the keys again. It ends both.</p>
</div>
