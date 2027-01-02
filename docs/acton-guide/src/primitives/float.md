# Floating-point numbers

`float` is Acton's 64-bit floating-point type.

Use it for values with a fractional part, such as measurements, ratios,
and scientific calculations.

<div class="beginner-content">
<p>A decimal point usually means a <code>float</code> literal. Use
floats for measurements and ratios, and do not be surprised by small
rounding artifacts in the last digits.</p>
</div>

```python
actor main(env):
    action def __startup__():
        distance = 12.5
        time = 4.0
        speed = distance / time

        print("speed:", speed)
        print("rounded:", round(speed, 2))
        print("formatted: %.2f" % speed)

        env.exit(0)
```

Floating-point arithmetic is approximate, not exact.

```python
a = 0.1
b = 0.2
print(a + b)    # 0.30000000000000004
```

`print` and `str` write a float with the fewest digits that stand for
exactly that number, at most 17, so `float(str(x))` is `x` again. To show
fewer digits, format the number, as in `"%.2f" % x`.

<div class="advanced-content">
<p>Floats trade exactness for range and speed. They are usually the
right tool for physical measurements and approximate calculations, but
not for values where exact decimal behavior is required. Equality on
computed floats is often brittle, so treat exact comparison with care
once values have gone through prior arithmetic.</p>
</div>

## Rounding a multiply and add

In `x * y + z`, Acton rounds the product to a 64-bit `float` before
adding `z`. This holds even with `--fast`. Use
[`std.math.fma(x, y, z)`](../stdlib/math.md) to round only once, after
both operations.

For example, let `x` be 1 + 2⁻²⁷ and `y` be 1 − 2⁻²⁷. Their exact product
is 1 − 2⁻⁵⁴, halfway between 1 and the next smaller `float`. It rounds
to 1, so `x * y - 1.0` gives zero. The fused operation
`std.math.fma(x, y, -1.0)` gives −2⁻⁵⁴.
