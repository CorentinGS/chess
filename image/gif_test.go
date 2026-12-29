package image

import (
	"bytes"
	"errors"
	stdimage "image"
	"image/color"
	"image/draw"
	"image/gif"
	"testing"

	"github.com/corentings/chess/v3"
)

func TestGIFUsesChangedFrameBounds(t *testing.T) {
	// The initial position includes both colors of all six piece types.
	positions := positionsAfter(t, "e2e4")
	positions = append(positions, positions[1])

	animation := encodeGIF(t, positions, nil)
	if len(animation.Image) != len(positions) {
		t.Fatalf("expected %d frames, got %d", len(positions), len(animation.Image))
	}
	if animation.LoopCount != 0 {
		t.Errorf("loop count = %d, want 0 (infinite loop)", animation.LoopCount)
	}
	for i, got := range animation.Delay {
		if got != 5 {
			t.Errorf("frame %d delay = %d, want 5", i, got)
		}
	}

	wantBounds := []stdimage.Rectangle{
		stdimage.Rect(0, 0, 360, 360),
		stdimage.Rect(180, 180, 225, 315), // e4 to e2
		stdimage.Rect(0, 0, 1, 1),         // nothing changed
	}
	for i, want := range wantBounds {
		if got := animation.Image[i].Bounds(); got != want {
			t.Errorf("frame %d bounds = %v, want %v", i, got, want)
		}
	}

	frames := compositeGIFFrames(animation)
	if !samePixels(frames[1], frames[2]) {
		t.Error("unchanged frame changed the displayed board")
	}
}

// Drawing only the changed squares must give the same board as drawing it all.
func TestGIFIncrementalFrameMatchesFullFrame(t *testing.T) {
	positions := positionsAfter(t, "e2e4", "d7d5", "e4d5", "g8f6", "f1b5", "c7c6", "g1f3", "c6b5", "e1g1")
	opts := &SVGOptions{Marks: map[chess.Square]color.Color{chess.E4: color.RGBA{R: 255, A: 255}}}
	frames := compositeGIFFrames(encodeGIF(t, positions, opts))
	for i, pos := range positions {
		full := compositeGIFFrames(encodeGIF(t, []*chess.Position{pos}, opts))[0]
		if !samePixels(frames[i], full) {
			t.Errorf("frame %d differs from the position drawn on its own", i)
		}
	}
}

func TestGIFRejectsInvalidInput(t *testing.T) {
	pos := chess.StartingPosition()
	tests := []struct {
		name      string
		positions []*chess.Position
		delay     int
		opts      *SVGOptions
	}{
		{name: "no positions", delay: 5},
		{name: "nil position", positions: []*chess.Position{pos, nil}, delay: 5},
		{name: "negative delay", positions: []*chess.Position{pos}, delay: -1},
		{name: "delay too large", positions: []*chess.Position{pos}, delay: 65536},
		{name: "board too large", positions: []*chess.Position{pos}, delay: 5, opts: &SVGOptions{SquareSize: 8192}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var buf bytes.Buffer
			if err := GIF(&buf, tt.positions, tt.delay, tt.opts); err == nil {
				t.Fatal("GIF returned nil error for invalid input")
			}
			if buf.Len() != 0 {
				t.Errorf("GIF wrote %d bytes for invalid input", buf.Len())
			}
		})
	}
	if err := GIF(nil, []*chess.Position{pos}, 5, nil); err == nil {
		t.Error("GIF returned nil error for a nil writer")
	}
}

func TestGIFReturnsWriterError(t *testing.T) {
	want := errors.New("write failed")
	err := GIF(errorWriter{err: want}, []*chess.Position{chess.StartingPosition()}, 5, nil)
	if !errors.Is(err, want) {
		t.Fatalf("GIF error = %v, want wrapped %v", err, want)
	}
}

func TestGIFOptions(t *testing.T) {
	light := color.RGBA{R: 240, G: 30, B: 20, A: 255}
	dark := color.RGBA{R: 20, G: 40, B: 230, A: 255}
	mark := color.RGBA{R: 20, G: 230, B: 40, A: 255}
	frame := compositeGIFFrames(encodeGIF(t, []*chess.Position{chess.StartingPosition()}, &SVGOptions{
		LightSquare: light,
		DarkSquare:  dark,
		Marks:       map[chess.Square]color.Color{chess.E4: mark},
	}))[0]

	// D5 and E4 are light squares, D4 is dark.
	if got := frame.RGBAAt(3*45+22, 3*45+22); got != light {
		t.Errorf("d5 = %v, want %v", got, light)
	}
	if got := frame.RGBAAt(3*45+22, 4*45+22); got != dark {
		t.Errorf("d4 = %v, want %v", got, dark)
	}
	// One fifth of the mark over four fifths of the square.
	if got, want := frame.RGBAAt(4*45+22, 4*45+22), (color.RGBA{R: 196, G: 70, B: 24, A: 255}); got != want {
		t.Errorf("marked e4 = %v, want %v", got, want)
	}
}

func TestGIFPerspective(t *testing.T) {
	pos, err := chess.ParseFEN("4k3/8/8/8/8/8/8/R3K3 w - - 0 1")
	if err != nil {
		t.Fatal(err)
	}
	opts := &SVGOptions{HideCoordinates: true}
	white := compositeGIFFrames(encodeGIF(t, []*chess.Position{pos}, opts))[0]
	opts.Perspective = chess.Black
	black := compositeGIFFrames(encodeGIF(t, []*chess.Position{pos}, opts))[0]

	a1White, a1Black := stdimage.Rect(0, 315, 45, 360), stdimage.Rect(315, 0, 360, 45)
	if !samePixels(white.SubImage(a1White), translate(black, a1Black, a1White.Min)) {
		t.Error("the a1 rook is not in the top right corner from Black's perspective")
	}
}

func TestGIFSquareSizeScalesPieces(t *testing.T) {
	pos, err := chess.ParseFEN("4k3/8/8/8/8/8/8/R3K3 w - - 0 1")
	if err != nil {
		t.Fatal(err)
	}
	for _, size := range []int{1, 15, 45, 90} {
		animation := encodeGIF(t, []*chess.Position{pos}, &SVGOptions{SquareSize: size, HideCoordinates: true})
		if got := animation.Config.Width; got != 8*size {
			t.Errorf("size %d: width = %d, want %d", size, got, 8*size)
		}
		if size < 15 {
			continue
		}
		// The rook on a1 spans about 9 to 36 of 45 units, at any scale.
		ink := inkBounds(compositeGIFFrames(animation)[0], stdimage.Rect(0, 7*size, size, 8*size), defaultDarkSquare)
		if got, want := ink.Dx(), size*28/45; got < want-2 || got > want+2 {
			t.Errorf("size %d: rook is %d pixels wide, want about %d", size, got, want)
		}
	}
}

func TestGIFHideCoordinates(t *testing.T) {
	pos, err := chess.ParseFEN("4k3/8/8/8/8/8/8/4K3 w - - 0 1")
	if err != nil {
		t.Fatal(err)
	}
	a1 := stdimage.Rect(0, 315, 45, 360)
	shown := compositeGIFFrames(encodeGIF(t, []*chess.Position{pos}, nil))[0]
	if inkBounds(shown, a1, defaultDarkSquare).Empty() {
		t.Error("a1 has no coordinates by default")
	}
	hidden := compositeGIFFrames(encodeGIF(t, []*chess.Position{pos}, &SVGOptions{HideCoordinates: true}))[0]
	if ink := inkBounds(hidden, a1, defaultDarkSquare); !ink.Empty() {
		t.Errorf("a1 has coordinates at %v although they are hidden", ink)
	}
}

func TestGIFIsDeterministic(t *testing.T) {
	marks := map[chess.Square]color.Color{}
	for sq := chess.A1; sq <= chess.H8; sq++ {
		marks[sq] = color.RGBA{R: uint8(sq) * 4, G: 255 - uint8(sq)*4, B: 128, A: 255}
	}
	var first []byte
	for range 5 {
		var buf bytes.Buffer
		if err := GIF(&buf, []*chess.Position{chess.StartingPosition()}, 5, &SVGOptions{Marks: marks}); err != nil {
			t.Fatal(err)
		}
		if first == nil {
			first = buf.Bytes()
		} else if !bytes.Equal(first, buf.Bytes()) {
			t.Fatal("two calls with the same input gave different output")
		}
	}
}

func TestRasterizePieceReturnsParseError(t *testing.T) {
	if _, err := rasterizePiece("bad.svg", `<svg><g transform="invalid"/></svg>`, 45); err == nil {
		t.Fatal("rasterizePiece returned nil error for invalid SVG")
	}
}

func TestAppendUniqueColorKeepsFullPalette(t *testing.T) {
	full := make(color.Palette, maxPaletteSize)
	for i := range full {
		full[i] = color.RGBA{R: uint8(i), A: 255}
	}
	if got := appendUniqueColor(full, color.RGBA{G: 1, A: 255}); len(got) != maxPaletteSize {
		t.Fatalf("palette length = %d, want %d", len(got), maxPaletteSize)
	}
}

func BenchmarkGIF(b *testing.B) {
	positions := positionsAfter(b, "e2e4", "e7e5", "g1f3", "b8c6")
	for b.Loop() {
		if err := GIF(&bytes.Buffer{}, positions, 5, nil); err != nil {
			b.Fatal(err)
		}
	}
}

// positionsAfter returns the starting position and the one after each move.
func positionsAfter(tb testing.TB, moves ...string) []*chess.Position {
	tb.Helper()
	game := chess.NewGame()
	positions := []*chess.Position{game.Position()}
	for _, move := range moves {
		if _, err := game.MoveText(move, chess.UCI(), nil); err != nil {
			tb.Fatal(err)
		}
		positions = append(positions, game.Position())
	}
	return positions
}

func encodeGIF(t *testing.T, positions []*chess.Position, opts *SVGOptions) *gif.GIF {
	t.Helper()
	var buf bytes.Buffer
	if err := GIF(&buf, positions, 5, opts); err != nil {
		t.Fatal(err)
	}
	animation, err := gif.DecodeAll(&buf)
	if err != nil {
		t.Fatal(err)
	}
	return animation
}

// compositeGIFFrames returns the full picture shown at each frame.
func compositeGIFFrames(animation *gif.GIF) []*stdimage.RGBA {
	bounds := stdimage.Rect(0, 0, animation.Config.Width, animation.Config.Height)
	canvas := stdimage.NewRGBA(bounds)
	frames := make([]*stdimage.RGBA, 0, len(animation.Image))
	for _, frame := range animation.Image {
		draw.Draw(canvas, frame.Bounds(), frame, frame.Bounds().Min, draw.Over)
		frames = append(frames, translate(canvas, bounds, bounds.Min))
	}
	return frames
}

// translate copies the src area of img to an image whose origin is dst.
func translate(img stdimage.Image, src stdimage.Rectangle, dst stdimage.Point) *stdimage.RGBA {
	out := stdimage.NewRGBA(stdimage.Rectangle{Min: dst, Max: dst.Add(src.Size())})
	draw.Draw(out, out.Bounds(), img, src.Min, draw.Src)
	return out
}

func samePixels(a, b stdimage.Image) bool {
	if a.Bounds() != b.Bounds() {
		return false
	}
	bounds := a.Bounds()
	for y := bounds.Min.Y; y < bounds.Max.Y; y++ {
		for x := bounds.Min.X; x < bounds.Max.X; x++ {
			if a.At(x, y) != b.At(x, y) {
				return false
			}
		}
	}
	return true
}

// inkBounds returns the part of area that is not the background color.
func inkBounds(img *stdimage.RGBA, area stdimage.Rectangle, background color.RGBA) stdimage.Rectangle {
	ink := stdimage.Rectangle{}
	for y := area.Min.Y; y < area.Max.Y; y++ {
		for x := area.Min.X; x < area.Max.X; x++ {
			if img.RGBAAt(x, y) != background {
				ink = ink.Union(stdimage.Rect(x, y, x+1, y+1))
			}
		}
	}
	return ink
}
