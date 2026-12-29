# image

## Introduction

**image** is a chess image utility that converts board positions into [SVG](https://en.wikipedia.org/wiki/Scalable_Vector_Graphics), or Scalable Vector Graphics, images and animated GIFs. SVG is written directly to an `io.Writer`; [oksvg](https://github.com/srwiley/oksvg) and [rasterx](https://github.com/srwiley/rasterx) rasterize the pieces for GIF output.

### Piece Set

The package ships with a single fixed piece set embedded from `internal/pieces/` (one SVG per color and piece type: `wK`, `wQ`, `wR`, `wB`, `wN`, `wP`, `bK`, …). The set cannot be changed at runtime; if you need custom piece artwork, fork the package or post-process the generated SVG.

## Usage

### SVG

The `SVG` function is the primary exported function of the package. It writes an SVG document to the `io.Writer` given. Rendering options are configured through an `SVGOptions` value; `nil` or a zero-valued `SVGOptions` uses defaults (white perspective, default square colors, 45px squares, with rank/file coordinates visible).

```go
f, err := os.Create("output.svg")
if err != nil {
    log.Fatal(err)
}
defer f.Close()

fenStr := "rnbqkbnr/pppppppp/8/8/3P4/8/PPP1PPPP/RNBQKBNR b KQkq - 0 1"
pos := &chess.Position{}
if err := pos.UnmarshalText([]byte(fenStr)); err != nil {
    log.Fatal(err)
}

if err := image.SVG(f, pos, nil); err != nil {
    log.Fatal(err)
}
```

### Square Colors

The default colors are `color.RGBA{235, 209, 166, 255}` for light squares and `color.RGBA{165, 117, 81, 255}` for dark squares. Both colors are opaque. Set `LightSquare` and `DarkSquare` on `SVGOptions` to customize them. Nil colors fall back to the defaults.

```go
white := color.RGBA{255, 255, 255, 255}
gray := color.RGBA{120, 120, 120, 255}

if err := image.SVG(f, pos, &image.SVGOptions{
    LightSquare: white,
    DarkSquare:  gray,
}); err != nil {
    log.Fatal(err)
}
```

### Marked Squares

`SVGOptions.Marks` highlights individual squares with a translucent overlay (fixed opacity 0.2; mark color controls hue only). A typical use is marking the squares involved in the previous move. Mark keys outside `A1`..`H8` and nil mark colors are ignored.

```go
yellow := color.RGBA{255, 255, 0, 255}
if err := image.SVG(f, pos, &image.SVGOptions{
    Marks: map[chess.Square]color.Color{
        chess.D2: yellow,
        chess.D4: yellow,
    },
}); err != nil {
    log.Fatal(err)
}
```

### Perspective

`SVGOptions.Perspective` selects the orientation of the board. White is the default. Any value other than `chess.Black` falls back to white without error.

```go
if err := image.SVG(f, pos, &image.SVGOptions{
    Perspective: chess.Black,
}); err != nil {
    log.Fatal(err)
}
```

### Square Size and Coordinates

`SquareSize` (in CSS pixels) scales the entire board. The default is 45. The board is always 8x8 squares, so the total SVG width and height are `8 * SquareSize`. A `SquareSize <= 0` falls back to the default. Set `HideCoordinates` to true to omit the rank and file labels.

```go
if err := image.SVG(f, pos, &image.SVGOptions{
    SquareSize:      90,
    HideCoordinates: true,
}); err != nil {
    log.Fatal(err)
}
```

### Animated GIF

`GIF` writes an animation with one frame per position. The delay between frames is in hundredths of a second; this example uses 50 (half a second). The animation loops forever.

```go
game := chess.NewGame()
for _, move := range []string{"e4", "e5", "Nf3", "Nc6"} {
    if _, err := game.MoveText(move, chess.SAN(), nil); err != nil {
        log.Fatal(err)
    }
}

f, err := os.Create("game.gif")
if err != nil {
    log.Fatal(err)
}
defer f.Close()

if err := image.GIF(f, game.Positions(), 50, nil); err != nil {
    log.Fatal(err)
}
```

`GIF` takes the same `SVGOptions` as `SVG`. Marks apply to every frame. `SquareSize` can be at most 8191, the limit of the GIF format.

### Errors

`SVG` returns a non-nil error when the writer is nil (`image: nil writer`), when the position is nil or has no board (`image: nil position`), or when an underlying write fails. The first write error is returned unchanged.

`GIF` checks its input before writing: it rejects a nil writer, an empty list, a nil position, a delay outside 0 to 65535, and a `SquareSize` that is too large. Encoding errors wrap the writer's error.

## Example Program

```go
package main

import (
    "image/color"
    "log"
    "os"

    "github.com/corentings/chess/v3"
    "github.com/corentings/chess/v3/image"
)

func main() {
    f, err := os.Create("output.svg")
    if err != nil {
        log.Fatal(err)
    }
    defer f.Close()

    fenStr := "rnbqkbnr/pppppppp/8/8/3P4/8/PPP1PPPP/RNBQKBNR b KQkq - 0 1"
    pos := &chess.Position{}
    if err := pos.UnmarshalText([]byte(fenStr)); err != nil {
        log.Fatal(err)
    }

    yellow := color.RGBA{255, 255, 0, 255}
    if err := image.SVG(f, pos, &image.SVGOptions{
        Marks: map[chess.Square]color.Color{
            chess.D2: yellow,
            chess.D4: yellow,
        },
    }); err != nil {
        log.Fatal(err)
    }
}
```
