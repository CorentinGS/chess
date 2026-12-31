package image

import (
	"errors"
	"fmt"
	stdimage "image"
	"image/color"
	"image/color/palette"
	"image/draw"
	"image/gif"
	"io"
	"strings"

	"github.com/srwiley/oksvg"
	"github.com/srwiley/rasterx"
	"golang.org/x/image/font"
	"golang.org/x/image/font/gofont/goregular"
	"golang.org/x/image/font/opentype"
	"golang.org/x/image/math/fixed"

	"github.com/corentings/chess/v3"
)

const (
	// maxGIFSize is the largest value of the 16-bit GIF size and delay fields.
	maxGIFSize     = 0xffff
	maxPaletteSize = 256
	// markAlpha is markOpacity as an 8-bit alpha value.
	markAlpha = 51
)

// GIF writes an animated GIF of the given positions, one frame per position.
// The animation loops forever. Delay is the time between frames in hundredths
// of a second, as in the standard library's image/gif package.
//
// It takes the same options as SVG; nil uses the defaults. Marks apply to
// every frame.
func GIF(w io.Writer, positions []*chess.Position, delay int, opts *Options) error {
	if w == nil {
		return errors.New("image: nil writer")
	}
	if len(positions) == 0 {
		return errors.New("image: GIF requires at least one position")
	}
	if delay < 0 || delay > maxGIFSize {
		return fmt.Errorf("image: GIF delay must be between 0 and %d hundredths of a second", maxGIFSize)
	}
	for _, pos := range positions {
		if pos == nil || pos.Board() == nil {
			return errors.New("image: nil position")
		}
	}

	o := normalizeOptions(opts)
	if o.squareSize > maxGIFSize/8 {
		return fmt.Errorf("image: GIF square size must be at most %d", maxGIFSize/8)
	}
	r, err := newGIFRenderer(o)
	if err != nil {
		return err
	}

	frames := &gif.GIF{
		Image: make([]*stdimage.Paletted, 0, len(positions)),
		Delay: make([]int, 0, len(positions)),
		Config: stdimage.Config{
			ColorModel: r.palette,
			Width:      r.canvas.Bounds().Dx(),
			Height:     r.canvas.Bounds().Dy(),
		},
	}
	for _, pos := range positions {
		frames.Image = append(frames.Image, r.frame(pos.Board().SquareMap()))
		frames.Delay = append(frames.Delay, delay)
	}
	if err = gif.EncodeAll(w, frames); err != nil {
		return fmt.Errorf("image: encode GIF: %w", err)
	}
	return nil
}

// gifRenderer draws successive positions on one canvas, so that each frame
// only holds the squares that changed since the previous one.
type gifRenderer struct {
	opts     renderOptions
	sprites  map[chess.Piece]*stdimage.RGBA
	face     font.Face
	palette  color.Palette
	canvas   *stdimage.RGBA
	previous map[chess.Square]chess.Piece
}

func newGIFRenderer(o renderOptions) (*gifRenderer, error) {
	sprites, err := loadPieceSprites(o.squareSize)
	if err != nil {
		return nil, err
	}
	face, err := coordinateFace(o.squareSize)
	if err != nil {
		return nil, err
	}
	boardSize := o.squareSize * 8
	return &gifRenderer{
		opts:    o,
		sprites: sprites,
		face:    face,
		palette: gifPalette(o),
		canvas:  stdimage.NewRGBA(stdimage.Rect(0, 0, boardSize, boardSize)),
	}, nil
}

// frame draws the squares that differ from the previous frame and returns the
// area that contains them.
func (r *gifRenderer) frame(current map[chess.Square]chess.Piece) *stdimage.Paletted {
	changed := stdimage.Rectangle{}
	size := r.opts.squareSize
	ranks, files := rankAndFileOrder(r.opts.perspective)
	for row, rank := range ranks {
		for column, file := range files {
			sq := chess.NewSquare(file, rank)
			if r.previous != nil && r.previous[sq] == current[sq] {
				continue
			}
			bounds := stdimage.Rect(column*size, row*size, (column+1)*size, (row+1)*size)
			r.drawSquare(bounds, sq, current[sq])
			if !r.opts.hideCoordinates {
				r.drawCoordinates(bounds, sq, column == 0, row == len(ranks)-1)
			}
			changed = changed.Union(bounds)
		}
	}
	r.previous = current
	if changed.Empty() {
		// A GIF frame cannot be empty.
		changed = stdimage.Rect(0, 0, 1, 1)
	}
	frame := stdimage.NewPaletted(changed, r.palette)
	draw.Draw(frame, changed, r.canvas, changed.Min, draw.Src)
	return frame
}

func (r *gifRenderer) drawSquare(bounds stdimage.Rectangle, sq chess.Square, p chess.Piece) {
	fill := stdimage.NewUniform(opaqueColor(squareColor(r.opts, sq)))
	draw.Draw(r.canvas, bounds, fill, stdimage.Point{}, draw.Src)
	if mark, ok := r.opts.marks[sq]; ok {
		draw.Draw(r.canvas, bounds, stdimage.NewUniform(translucentMark(mark)), stdimage.Point{}, draw.Over)
	}
	if sprite := r.sprites[p]; sprite != nil {
		draw.Draw(r.canvas, bounds, sprite, stdimage.Point{}, draw.Over)
	}
}

// drawCoordinates places the labels like svgRenderer.renderCoordinates.
func (r *gifRenderer) drawCoordinates(bounds stdimage.Rectangle, sq chess.Square, showRank, showFile bool) {
	size := r.opts.squareSize
	textColor := r.opts.darkSquare
	if isDarkSquare(sq) {
		textColor = r.opts.lightSquare
	}
	drawer := font.Drawer{
		Dst:  r.canvas,
		Src:  stdimage.NewUniform(opaqueColor(textColor)),
		Face: r.face,
	}
	if showRank {
		drawer.Dot = fixed.P(bounds.Min.X+size/20, bounds.Min.Y+size*5/20)
		drawer.DrawString(sq.Rank().String())
	}
	if showFile {
		label := sq.File().String()
		width := drawer.MeasureString(label).Ceil()
		drawer.Dot = fixed.P(bounds.Min.X+size*19/20-width, bounds.Min.Y+size-size/15)
		drawer.DrawString(label)
	}
}

func coordinateFace(squareSize int) (font.Face, error) {
	parsed, err := opentype.Parse(goregular.TTF)
	if err != nil {
		return nil, fmt.Errorf("image: parse coordinate font: %w", err)
	}
	face, err := opentype.NewFace(parsed, &opentype.FaceOptions{
		Size:    float64(coordinateFontSize(squareSize)),
		DPI:     72, // one point is one pixel
		Hinting: font.HintingFull,
	})
	if err != nil {
		return nil, fmt.Errorf("image: load coordinate font: %w", err)
	}
	return face, nil
}

func loadPieceSprites(squareSize int) (map[chess.Piece]*stdimage.RGBA, error) {
	sprites := make(map[chess.Piece]*stdimage.RGBA, len(pieceSVGs))
	for _, c := range []chess.Color{chess.White, chess.Black} {
		for pieceType := range pieceTypeMap {
			if pieceType == chess.NoPieceType {
				continue
			}
			p := chess.NewPiece(pieceType, c)
			name := pieceFileName(p)
			svg, err := piecesFS.ReadFile(name)
			if err != nil {
				return nil, fmt.Errorf("image: read piece SVG %q: %w", name, err)
			}
			sprite, err := rasterizePiece(name, string(svg), squareSize)
			if err != nil {
				return nil, err
			}
			sprites[p] = sprite
		}
	}
	return sprites, nil
}

func rasterizePiece(name, svg string, squareSize int) (*stdimage.RGBA, error) {
	icon, err := oksvg.ReadIconStream(strings.NewReader(svg), oksvg.StrictErrorMode)
	if err != nil {
		return nil, fmt.Errorf("image: parse piece SVG %q: %w", name, err)
	}
	// The assets declare a size but no viewBox, which scaling needs.
	icon.ViewBox.W, icon.ViewBox.H = pieceBaseSize, pieceBaseSize
	icon.SetTarget(0, 0, float64(squareSize), float64(squareSize))
	sprite := stdimage.NewRGBA(stdimage.Rect(0, 0, squareSize, squareSize))
	scanner := rasterx.NewScannerGV(squareSize, squareSize, sprite, sprite.Bounds())
	icon.Draw(rasterx.NewDasher(squareSize, squareSize, scanner), 1)
	return sprite, nil
}

// gifPalette holds the exact board colors, then general-purpose ones for the
// anti-aliased piece and label edges.
func gifPalette(o renderOptions) color.Palette {
	p := make(color.Palette, 0, maxPaletteSize)
	for _, c := range []color.Color{o.lightSquare, o.darkSquare, color.Black, color.White} {
		p = appendUniqueColor(p, opaqueColor(c))
	}
	// Go through the squares in order: map order would change the output
	// from one call to the next.
	for sq := chess.A1; sq <= chess.H8; sq++ {
		if mark, ok := o.marks[sq]; ok {
			p = appendUniqueColor(p, markedColor(squareColor(o, sq), mark))
		}
	}
	for _, c := range palette.Plan9 {
		p = appendUniqueColor(p, c)
	}
	return p
}

func appendUniqueColor(p color.Palette, c color.Color) color.Palette {
	c = color.RGBAModel.Convert(c)
	if len(p) >= maxPaletteSize {
		return p
	}
	for _, existing := range p {
		if existing == c {
			return p
		}
	}
	return append(p, c)
}

func squareColor(o renderOptions, sq chess.Square) color.Color {
	if isDarkSquare(sq) {
		return o.darkSquare
	}
	return o.lightSquare
}

// opaqueColor drops the alpha channel, as colorToHex does for SVG.
func opaqueColor(c color.Color) color.RGBA {
	r, g, b, _ := c.RGBA()
	return color.RGBA{R: uint8(r >> 8), G: uint8(g >> 8), B: uint8(b >> 8), A: 0xff}
}

func translucentMark(c color.Color) color.NRGBA {
	o := opaqueColor(c)
	return color.NRGBA{R: o.R, G: o.G, B: o.B, A: markAlpha}
}

// markedColor returns the color that drawSquare produces for a marked square.
func markedColor(base, mark color.Color) color.Color {
	px := stdimage.NewRGBA(stdimage.Rect(0, 0, 1, 1))
	px.Set(0, 0, opaqueColor(base))
	draw.Draw(px, px.Bounds(), stdimage.NewUniform(translucentMark(mark)), stdimage.Point{}, draw.Over)
	return px.At(0, 0)
}
