Complex Functions
================

The graph of a function $f\colon \mathbb{C} \to \mathbb{C}$ has four
real dimensions. `geom_function_complex()` uses the two axes for the
input $z$ and color for the output $f(z)$, which is known as *domain
coloring*. Contours can be drawn on top.

Most examples below use one function, which has zeros at $\pm i$ and
poles at $\pm 1$:

$$f(z) = \frac{z^2 + 1}{z^2 - 1}.$$

``` r
f <- function(z) (z^2 + 1) / (z^2 - 1)

ggplot() +
  geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
  coord_equal(expand = FALSE)
```

![](complex-functions_files/figure-gfm/first-1.jpeg)<!-- -->

`fun` takes a vector of complex numbers, so ordinary R arithmetic and
functions such as `exp()`, `sin()` and `sqrt()` work. `xlim` is the
range of the real part and `ylim` that of the imaginary part.

The legend is a disc of complex numbers. The angle is the argument
$\arg f(z)$, and the distance from the center is the modulus $|f(z)|$,
from 0 to $\infty$. Read a color in the plot by finding it in the disc:
the middle of the plot is cyan, so $f(0)$ is a negative real number (it
is $-1$).

# The four styles

In every style the **hue is the argument**. Positive real numbers are
red, negative ones cyan. The styles differ in **what the lightness
shows**:

| Style | Lightness shows |
|:---|:---|
| `"modulus"` (default) | the modulus, from black at 0 to white at $\infty$ |
| `"phase"` | nothing; it is constant |
| `"bands"` | the position between one power of 2 and the next, $\log_2 \lvert f(z)\rvert$ without its whole part |
| `"tiles"` | the same, and also the position within a twelfth of a turn |

Choose a style with the scale:

``` r
p <- ggplot() +
  geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
  coord_equal(expand = FALSE)
```

## `"modulus"`

``` r
p + scale_fill_complex(style = "modulus")
```

![](complex-functions_files/figure-gfm/modulus-1.jpeg)<!-- -->

Zeros are black and poles are white, so both are found at a glance, and
nothing else in the plot has an edge.

Sizes are hard to judge beyond “small, about 1, large”. Where the
modulus is large everywhere, as for a polynomial far from its zeros, the
plot is pale and the hue faint.

## `"phase"`

``` r
p + scale_fill_complex(style = "phase")
```

![](complex-functions_files/figure-gfm/phase-1.jpeg)<!-- -->

This is a *phase portrait*. The hue is equally clear everywhere, however
large or small the function is.

Zeros and poles are the points where all hues meet. Going around a zero
counterclockwise, the hues follow the legend: red, yellow, green, cyan,
blue. Around a pole they run backwards. The number of times each hue
appears is the order of the zero or pole.

Telling a zero from a pole takes that careful look, and the modulus is
not shown at all.

## `"bands"`

``` r
p + scale_fill_complex(style = "bands")
```

![](complex-functions_files/figure-gfm/bands-1.jpeg)<!-- -->

Every edge is a curve on which the modulus is a power of 2. Lightness
grows with the modulus and drops at the next power, so the light side of
an edge is the smaller side. Narrow bands mean that the modulus changes
fast.

All bands look alike, so the plot shows how the modulus changes, not how
large it is: $1 \le |f| < 2$ looks the same as $2 \le |f| < 4$.

## `"tiles"`

``` r
p + scale_fill_complex(style = "tiles")
```

![](complex-functions_files/figure-gfm/tiles-1.jpeg)<!-- -->

Edges are now curves of constant modulus and curves of constant
argument, twelve to a turn. The two kinds cross at right angles wherever
the function is analytic and its derivative is not zero, so the plot
shows how the function maps small shapes. Exceptions stand out: at
$z = 0$ the derivative of $f$ is zero, and twice the usual number of
curves meet.

This is the busiest style. Where the function changes fast, the tiles
become too small to see.

# Side by side

The same six functions in each style. The last one, the complex
conjugate $\bar z$, is not analytic. Around its zero the hues run
backwards, as they do around a pole.

``` r
functions <- list(
  "z^3 - 1"               = function(z) z^3 - 1,
  "(z^2 + 1) / (z^2 - 1)" = f,
  "sin(2 * z)"            = function(z) sin(2 * z),
  "exp(1 / z)"            = function(z) exp(1 / z),
  "sqrt(z)"               = sqrt,
  "bar(z)"                = Conj
)

each_function <- lapply(names(functions), function(name) {
  geom_function_complex(
    data = data.frame(name = factor(name, names(functions))),
    fun = functions[[name]], xlim = c(-2, 2), ylim = c(-2, 2), n = 200
  )
})

six <- ggplot() +
  each_function +
  facet_wrap(~ name, labeller = label_parsed) +
  coord_equal(expand = FALSE) +
  theme(panel.spacing.x = grid::unit(1, "lines"))
```

``` r
six + scale_fill_complex(style = "modulus")
```

![](complex-functions_files/figure-gfm/six-modulus-1.jpeg)<!-- -->

``` r
six + scale_fill_complex(style = "phase")
```

![](complex-functions_files/figure-gfm/six-phase-1.jpeg)<!-- -->

``` r
six + scale_fill_complex(style = "bands")
```

![](complex-functions_files/figure-gfm/six-bands-1.jpeg)<!-- -->

``` r
six + scale_fill_complex(style = "tiles")
```

![](complex-functions_files/figure-gfm/six-tiles-1.jpeg)<!-- -->

# Contours

`type = "contour"` draws the curves on which one part of the value is
constant. `part` chooses the part.

``` r
one_part <- function(part) {
  geom_function_complex(
    data = data.frame(part = part), fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
    type = "contour", part = part
  )
}

ggplot() +
  one_part("mod") + one_part("arg") + one_part("re") + one_part("im") +
  facet_wrap(~ factor(part, c("mod", "arg", "re", "im"))) +
  coord_equal(expand = FALSE) +
  theme(panel.spacing.x = grid::unit(1, "lines"))
```

![](complex-functions_files/figure-gfm/parts-1.jpeg)<!-- -->

| `part` | Curves of constant | Default levels |
|:---|:---|:---|
| `"mod"` (default) | modulus | powers of 2, or of 4, 8, … if the function varies a lot |
| `"arg"` | argument | the twelve multiples of $\pi/6$ |
| `"re"` | real part | evenly spaced |
| `"im"` | imaginary part | the same as for `"re"` |

`breaks` sets the levels, with angles in radians.

## Contours over colors

Contours and colors combine freely. Over the `"phase"` style, contours
of the modulus add what that style lacks, and the plot stays calmer than
`"bands"`:

``` r
p +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2), type = "contour", part = "mod"
  ) +
  scale_fill_complex(style = "phase")
```

![](complex-functions_files/figure-gfm/phase-mod-1.jpeg)<!-- -->

Adding the argument gives the information of `"tiles"` in lines:

``` r
p +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
    type = "contour", part = "mod", colour = "white"
  ) +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2), type = "contour", part = "arg"
  ) +
  scale_fill_complex(style = "phase")
```

![](complex-functions_files/figure-gfm/phase-mod-arg-1.jpeg)<!-- -->

The real and imaginary parts show the inverse image of a square grid:

``` r
p +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
    type = "contour", part = "re", breaks = -5:5, colour = "white"
  ) +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
    type = "contour", part = "im", breaks = -5:5
  )
```

![](complex-functions_files/figure-gfm/modulus-re-im-1.jpeg)<!-- -->

One level is often enough. Here is the unit circle’s inverse image,
where $|f(z)| = 1$:

``` r
p +
  geom_function_complex(
    fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
    type = "contour", breaks = 1, linewidth = 0.8
  )
```

![](complex-functions_files/figure-gfm/unit-1.jpeg)<!-- -->

## Branch cuts

`sqrt()` jumps along the negative real axis, from positive to negative
imaginary values. The jump shows as an edge in the colors. An ordinary
contour algorithm takes the function to be continuous, so it draws a
line along the jump for every level in between, as on the left. The
function has none of these values there, and `geom_function_complex()`
leaves the lines out:

``` r
levels <- c(-0.75, -0.5, -0.25, 0.25, 0.5, 0.75)

root <- ggplot() +
  geom_function_complex(fun = sqrt) +
  coord_equal(expand = FALSE)

ordinary <- root +
  geom_function_2d_1d(
    fun = function(v) Im(sqrt(complex(real = v[1], imaginary = v[2]))),
    xlim = c(-1, 1), ylim = c(-1, 1),
    type = "contour", breaks = levels, colour = "black"
  ) +
  ggtitle("Ordinary contours")

complex <- root +
  geom_function_complex(fun = sqrt, type = "contour", part = "im", breaks = levels) +
  ggtitle("Complex contours")

ordinary + complex + plot_layout(guides = "collect")
```

![](complex-functions_files/figure-gfm/cuts-1.jpeg)<!-- -->

## How contours are found

With the optional [isobandf](https://github.com/dkahle/isobandf)
package, the search for contours is refined near each curve. Without it,
a regular grid of 129 by 129 points is used, and a message says so.
Either way, each point of a contour is then moved to where the function
takes the level. Curves much smaller than a sixty-fourth of the plot can
be missed; `n`, or `contour_args` with isobandf, makes the search finer.
See `?geom_function_complex`.

# Your own colors

A palette is a function from complex numbers to colors. It can be
thought of as a picture painted on the plane of outputs, which the plot
pulls back to the plane of inputs.

``` r
# Domain coloring as it is usually done, with HSL colors
hsl <- function(z) {
  hue <- (Arg(z) / (2 * pi)) %% 1
  lightness <- 2 / pi * atan(Mod(z))
  hsv(hue, s = pmin(2 - 2 * lightness, 1), v = pmin(2 * lightness, 1))
}

# A chessboard in polar coordinates
polar_board <- function(z) {
  step <- 2 * pi / 12
  odd <- (floor(log(Mod(z)) / step) + floor(Arg(z) / step)) %% 2 == 1
  ifelse(odd, "grey15", "grey95")
}

# A chessboard with unit squares
square_board <- function(z) {
  odd <- (floor(Re(z)) + floor(Im(z))) %% 2 == 1
  ifelse(odd, "grey15", "grey95")
}
```

``` r
own <- function(palette, title) {
  p + scale_fill_complex(palette = palette, guide = "none") + ggtitle(title)
}

own(hsl, "hsl") + own(polar_board, "polar_board") + own(square_board, "square_board")
```

![](complex-functions_files/figure-gfm/own-1.jpeg)<!-- -->

The HSL version is the familiar one, and more vivid than the built-in
styles. Its hues are not equally light, though. Yellow, cyan and magenta
form bright rays that look like features of the function. That is why
the built-in styles use the OKLCH color space, where equal lightness
looks equal, with the same vividness for every hue. On the
constant-lightness circle of each:

``` r
wheel <- function(scale, title) {
  ggplot() +
    geom_function_complex(fun = function(z) z / Mod(z)) +
    scale +
    coord_equal(expand = FALSE) +
    ggtitle(title)
}

wheel(scale_fill_complex(palette = hsl, guide = "none"), "hsl") +
  wheel(scale_fill_complex(style = "phase", guide = "none"), "phase")
```

![](complex-functions_files/figure-gfm/wheels-1.jpeg)<!-- -->

# Which one to use

| To show | Use |
|:---|:---|
| where the zeros and poles are | `"modulus"` |
| the argument, or the order of zeros and poles | `"phase"` |
| how fast the modulus changes, and in which direction | `"bands"`, or `"phase"` with `"mod"` contours |
| how the function maps small shapes | `"tiles"`, or `"mod"` and `"arg"` contours |
| the inverse image of a grid | `"re"` and `"im"` contours |
| the exact place where the value has a given size or angle | a contour with `breaks` |

Every style relies on hue, which some readers cannot tell apart and
which is lost in black and white print. Contours of the argument, or
`"tiles"`, show it without hue.

# More

**One part of the value.** The raster also computes `mod`, `arg`, `re`
and `im`, for use with any ggplot2 scale:

``` r
ggplot() +
  geom_function_complex(
    aes(fill = after_stat(re)), fun = exp, xlim = c(-2, 2), ylim = c(-6, 6)
  ) +
  scale_fill_gradient2("Re(exp(z))") +
  coord_cartesian(expand = FALSE)
```

![](complex-functions_files/figure-gfm/re-1.jpeg)<!-- -->

**Points on top.** Map `Re(z)` and `Im(z)` to the axes. The circles
below are the solutions of $z^5 + z + 1 = 0$, computed by `polyroot()`.
Each surrounds a zero of the function.

``` r
roots <- data.frame(z = polyroot(c(1, 1, 0, 0, 0, 1)))

ggplot() +
  geom_function_complex(
    fun = function(z) z^5 + z + 1, xlim = c(-1.5, 1.5), ylim = c(-1.5, 1.5)
  ) +
  geom_point(aes(Re(z), Im(z)), data = roots, shape = 21, size = 4, colour = "white") +
  scale_fill_complex(style = "bands") +
  coord_equal(expand = FALSE)
```

![](complex-functions_files/figure-gfm/roots-1.jpeg)<!-- -->

**Complex data.** The color scales work for any layer that maps a
complex variable to `colour` or `fill`. Here are the first 60 powers of
one number:

``` r
powers <- data.frame(z = (0.97 * exp(0.3i))^(1:60))

ggplot(powers, aes(Re(z), Im(z), colour = z)) +
  geom_point(size = 3) +
  coord_equal()
```

![](complex-functions_files/figure-gfm/data-1.jpeg)<!-- -->

**Parameters.** `args` passes further arguments to the function:

``` r
each_power <- lapply(c(-2, 2, 3), function(k) {
  geom_function_complex(
    data = data.frame(k = k), fun = function(z, k) z^k, args = list(k = k),
    xlim = c(-1, 1), ylim = c(-1, 1), n = 200
  )
})

ggplot() +
  each_power +
  facet_wrap(~ k, labeller = label_both) +
  scale_fill_complex(style = "tiles") +
  coord_equal(expand = FALSE) +
  theme(panel.spacing.x = grid::unit(1.5, "lines"))
```

![](complex-functions_files/figure-gfm/args-1.jpeg)<!-- -->
