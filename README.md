# sml-canvas2d

[![CI](https://github.com/sjqtentacles/sml-canvas2d/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-canvas2d/actions/workflows/ci.yml)

A backend-agnostic **immediate 2D drawing-command model** in pure Standard ML.
You build an immutable display list of paths, rectangles, text, and affine
transforms, then render the **same scene** through two deterministic backends:

- **`toImage`** — rasterizes onto an [`sml-image`](https://github.com/sjqtentacles/sml-image)
  RGBA8 image via the [`sml-raster`](https://github.com/sjqtentacles/sml-raster)
  primitives. This is the golden-image carrier the rest of the GUI stack
  (`sml-ui`) is tested with, headlessly.
- **`toSvg`** — serializes to an SVG document string, every coordinate formatted
  with `fmtReal` (decimal point always, leading `-` never `~`), reusing the
  canonical [`sml-svg`](https://github.com/sjqtentacles/sml-svg) convention.

Both backends are pure and **byte-identical across MLton and Poly/ML** — the
rasterizer rounds coordinates with `floor(x + 0.5)` rather than `Real.round`
precisely so bezier-flattened pixels never diverge between compilers (a
regression the test suite locks down with golden checksums).

![canvas2d logo, rasterized](assets/logo.png)

## API

```sml
structure Canvas2d : sig
  type color = Color.rgba
  type rect  = { x : real, y : real, w : real, h : real }

  type xform
  val identity  : xform
  val translate : real * real -> xform
  val scale     : real * real -> xform
  val rotate    : real -> xform                 (* radians *)
  val compose   : xform * xform -> xform        (* matrix product m1*m2 *)
  val apply     : xform -> real * real -> real * real

  datatype pathseg =
      MoveTo of real * real | LineTo of real * real
    | QuadTo of (real*real) * (real*real)
    | CubicTo of (real*real) * (real*real) * (real*real)
    | Close

  datatype cmd =
      Save | Restore | SetTransform of xform | Transform of xform
    | Fill of { path : pathseg list, color : color }
    | Stroke of { path : pathseg list, color : color, width : real }
    | FillRect of rect * color
    | Text of { x : real, y : real, text : string, color : color, scale : int }
    | Clip of rect

  type scene = cmd list

  val toImage : { width : int, height : int, background : color } -> scene -> Image.image
  val toSvg   : { width : int, height : int } -> scene -> string
  val fmtReal : real -> string
end
```

### Example

```sml
open Canvas2d
val green : color = { r = 0.0, g = 1.0, b = 0.0, a = 1.0 }
val red   : color = { r = 1.0, g = 0.0, b = 0.0, a = 1.0 }
val white : color = { r = 1.0, g = 1.0, b = 1.0, a = 1.0 }

val scene : scene =
  [ FillRect ({ x = 4.0, y = 4.0, w = 40.0, h = 20.0 }, red)
  , Fill { path = [ MoveTo (60.0, 4.0), LineTo (90.0, 4.0), LineTo (75.0, 30.0), Close ]
         , color = green } ]

val img = toImage { width = 100, height = 40, background = white } scene  (* Image.image *)
val svg = toSvg   { width = 100, height = 40 } scene                      (* SVG string  *)
```

`make example` renders one scene through both backends, writing
[`assets/logo.png`](assets/logo.png) (above) and
[`assets/logo.svg`](assets/logo.svg):

```svg
<svg xmlns="http://www.w3.org/2000/svg" width="240" height="160" viewBox="0 0 240 160">
  <rect x="20.0" y="24.0" width="80.0" height="52.0" fill="#3b82f6ff"/>
  <path d="M 128.0 24.0 L 212.0 24.0 L 170.0 78.0 Z" fill="#22c55eff" fill-rule="evenodd"/>
  <path d="M 20.0 132.0 L 25.0 129.125 ... L 224.0 130.0" fill="none" stroke="#f59e0bff" stroke-width="3.0"/>
  <text x="26.0" y="38.0" font-family="monospace" font-size="21" fill="#f8fafcff">CANVAS2D</text>
</svg>
```

## Scope notes (v1)

- **Built-in text, no font dependency.** `toImage` takes no external font; text
  is drawn with a small built-in **5×7 bitmap font** (A–Z with lowercase folded
  to uppercase, 0–9, space, `-`, `.`, `:`; unknown glyphs advance blank). This
  keeps canvas2d dependency-faithful — it vendors only
  `sml-image`/`sml-raster`/`sml-color`/`sml-svg`, with **no** `sml-font` and no
  runtime BDF file. (Full font-based text layout lives upstack in
  `sml-text-layout` / `sml-ui`.)
- **Color & alpha.** Colors are `Color.rgba` (real channels in `[0,1]`); the
  raster backend packs them via `Color.pack` and draws shapes opaquely. Alpha is
  honored exactly in `toSvg` (emitted as `#rrggbbaa`).
- **Clip.** `Clip` is applied by `FillRect` and `Text` (cheap rect
  intersection); arbitrary path fills/strokes are clipped to the image bounds.
- **Paths.** Each `MoveTo` starts a sub-path and `Close` ends it, returning to
  its start. `Fill` closes every sub-path and is even-odd over all of them in
  both backends; `toImage` paints the pixels whose centre is inside, so a filled
  rectangle covers what `FillRect` does.
- **Stroke width** is in user units: the current transform scales it, by the
  square root of its determinant.
- **Transforms** are baked into coordinates in both backends (not emitted as a
  separate SVG `transform` attribute), so the two outputs stay consistent.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # render assets/logo.png + assets/logo.svg
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-canvas2d
smlpkg sync
```

Reference `src/canvas2d.mlb` from your own `.mlb` (MLton / MLKit), or feed
`test/sources.mlb` / `src/canvas2d.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML (Variant B)
src/
  canvas2d.sig   CANVAS2D signature
  canvas2d.sml   command model + raster/SVG backends + built-in 5x7 font
  canvas2d.mlb   library basis (pulls the vendored deps)
lib/github.com/sjqtentacles/                  vendored deps (byte-identical)
  sml-color/  sml-inflate/  sml-image/  sml-raster/  sml-pretty/  sml-svg/
examples/
  demo.sml       one scene -> assets/logo.png + assets/logo.svg
test/
  harness.sml    shared assertion harness
  test.sml       raster/transform/svg + pixel-determinism checksums (55 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

CI uses **Variant B** (Poly/ML 5.9.1 from source) to match `sml-image`'s
variant (it vendors the image/raster codec stack).

## Tests

55 deterministic checks: empty scene equals a raster blank; `FillRect` is
byte-exact against the raw `sml-raster` primitive; `Fill` is checked pixel by
pixel against a point-in-polygon test; sub-paths, stroke widths and coordinates
far off the image; bezier
flattening is deterministic and fills correctly; `apply` for
identity/translate/scale/rotate(π/2)/compose; the `Transform` command, the
`Save`/`Restore` stack, and `Clip`; a golden SVG string with all coordinates
`fmtReal`-formatted; and **golden pixel checksums** (triangle / bezier-stroke /
text) that are identical on both compilers. Run `make all-tests` to verify
identical output under MLton and Poly/ML.

## License

MIT. See [LICENSE](LICENSE).
