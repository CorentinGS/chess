// Internal move-text notation for the MoveTextCodec (see ADR-013).
//
// The notation types here (algebraicNotation, longAlgebraicNotation,
// uciNotation) are dispatch targets for MoveTextCodec, not a public surface.
// SAN parse and resolution live in notation_resolver.go, and the public codec
// API is in move_text_codec.go.

package chess

import (
	"fmt"
	"regexp"
	"strings"
	"sync"
)

// moveComponents represents the parsed components of an algebraic notation move.
type moveComponents struct {
	piece      string
	originFile string
	originRank string
	capture    string
	file       string
	rank       string
	promotes   string
	castles    string
}

// emptyComponents is an empty moveComponents struct
//
//nolint:gochecknoglobals // false positive.
var emptyComponents = moveComponents{}

// pgnRegex is a regular expression to parse PGN strings
//
//nolint:gochecknoglobals // false positive.
var pgnRegex = regexp.MustCompile(`^(?:([RNBQKP]?)([abcdefgh]?)(\d?)(x?)([abcdefgh])(\d)(=[QRBN])?|(O-O(?:-O)?))([+#!?]|e\.p\.)*$`)

// Use string pools for common strings to reduce allocations.
var (
	//nolint:gochecknoglobals // false positive
	stringPool = sync.Pool{
		New: func() any {
			return new(strings.Builder)
		},
	}
)

func getStringBuilder() *strings.Builder {
	sb, ok := stringPool.Get().(*strings.Builder)
	if !ok || sb == nil {
		return new(strings.Builder)
	}
	return sb
}

// Constants for common strings to avoid allocations.
const (
	kingStr    = "K"
	queenStr   = "Q"
	rookStr    = "R"
	bishopStr  = "B"
	knightStr  = "N"
	castleKS   = "O-O"
	castleQS   = "O-O-O"
	equalStr   = "="
	checkStr   = "+"
	mateStr    = "#"
	captureStr = "x"
)

// Pre-allocate piece type lookup tables for faster hot-path encoding.
var (
	pieceTypeToChar = [7]string{
		King:        kingStr,
		Queen:       queenStr,
		Rook:        rookStr,
		Bishop:      bishopStr,
		Knight:      knightStr,
		Pawn:        "",
		NoPieceType: "",
	}

	uciPromoToPieceType = [256]PieceType{
		'n': Knight,
		'b': Bishop,
		'r': Rook,
		'q': Queen,
	}
)

func pieceTypeChar(p PieceType) string {
	if p < NoPieceType || int(p) >= len(pieceTypeToChar) {
		return ""
	}
	return pieceTypeToChar[p]
}

// uciNotation is a more computer friendly alternative to algebraic
// notation.  This notation uses the same format as the UCI (Universal Chess
// Interface).  Examples: e2e4, e7e5, e1g1 (white short castling), e7e8q (for promotion).
type uciNotation struct{}

// String implements the fmt.Stringer interface and returns
// the notation's name.
func (uciNotation) String() string {
	return "UCI notation"
}

// Encode implements the encoder interface.
func (uciNotation) Encode(pos *Position, m Move) string {
	const maxLen = 5
	// Null move: encode as "0000" (UCI convention).
	if m.HasTag(Null) {
		return "0000"
	}
	// Get a string builder from the pool
	sb := getStringBuilder()
	sb.Reset()
	defer stringPool.Put(sb)

	// Exact size needed: 4 chars for squares + up to 1 for promotion
	sb.Grow(maxLen)

	s1Bytes := m.From().Bytes()
	sb.WriteByte(s1Bytes[0])
	sb.WriteByte(s1Bytes[1])

	// Chess960 castling uses the king-to-rook form (e.g. "e1h1") per the
	// UCI_Chess960 convention, not the standard king-to-destination form
	// ("e1g1"). The rook origin is the nearest friendly rook on the king's
	// back rank, derived from the board. Without a position the move falls
	// back to the king's destination square, matching the standard encoding.
	to := m.To()
	if pos != nil && pos.variant == Chess960 && m.HasTag(KingSideCastle|QueenSideCastle) {
		if rookFrom, _ := castleRookMove(&pos.board, m, castleKingColor(m.From())); rookFrom != NoSquare {
			to = rookFrom
		}
	}
	toBytes := to.Bytes()
	sb.WriteByte(toBytes[0])
	sb.WriteByte(toBytes[1])
	if m.Promotion() != NoPieceType {
		sb.WriteString(m.Promotion().String())
	}

	return sb.String()
}

// Decode implements the decoder interface.
func (uciNotation) Decode(pos *Position, s string) (Move, error) {
	// Null move: "0000" is the UCI convention.
	if s == "0000" {
		return NewNullMove(), nil
	}

	const promoLen = 5

	l := len(s)
	if l < 4 || l > 5 {
		return Move{}, fmt.Errorf("chess: invalid UCI notation length %d in %q", l, s)
	}
	if s[0] < 'a' || s[0] > 'h' {
		return Move{}, fmt.Errorf("chess: invalid UCI notation sq:0 file:%c", s[0])
	}
	if s[1] < '1' || s[1] > '8' {
		return Move{}, fmt.Errorf("chess: invalid UCI notation sq:0 rank:%c", s[1])
	}
	if s[2] < 'a' || s[2] > 'h' {
		return Move{}, fmt.Errorf("chess: invalid UCI notation sq:1 file:%c", s[2])
	}
	if s[3] < '1' || s[3] > '8' {
		return Move{}, fmt.Errorf("chess: invalid UCI notation sq:1 rank:%c", s[3])
	}

	// Convert directly instead of using map lookups
	s1 := Square((s[0] - 'a') + (s[1]-'1')*8)
	s2 := Square((s[2] - 'a') + (s[3]-'1')*8)

	if s1 < A1 || s1 > H8 || s2 < A1 || s2 > H8 {
		return Move{}, fmt.Errorf("chess: invalid squares in UCI notation %q", s)
	}

	m := Move{s1: s1, s2: s2}

	// Promotion (Use a precomputed lookup)
	if l == promoLen {
		promo := uciPromoToPieceType[s[4]]
		if promo == NoPieceType {
			return Move{}, fmt.Errorf("chess: invalid promotion piece in UCI notation %q", s)
		}
		m.promo = promo
	}

	// Chess960 castling may arrive in the king-to-rook form ("e1h1") from
	// engines using the UCI_Chess960 option. Resolve it to the canonical
	// castle, whose destination is the standard king square (g1/c1). Plain
	// moves and the standard king-to-destination form fall through unchanged.
	if castle, ok := chess960UCICastleMove(pos, m); ok {
		return castle, nil
	}

	if pos == nil {
		return m, nil
	}

	tag, _ := newLegality(pos, generateLegalAnnotated).legal(m)
	m.tags = tag

	return m, nil
}

// castleKingColor returns the color of a king making a castle from kingFrom.
// Legal castles always originate on rank 1 for White or rank 8 for Black.
func castleKingColor(kingFrom Square) Color {
	if kingFrom.Rank() == Rank1 {
		return White
	}
	return Black
}

// chess960UCICastleMove resolves a Chess960 king-to-rook castling candidate
// such as "e1h1" to its canonical Move. The returned Move carries the castle
// tag and the standard king destination (g1/c1). A promotion, non-Chess960
// position, king capture, or plain step never matches a castle. The second
// result is false when no legal castle matches.
func chess960UCICastleMove(pos *Position, candidate Move) (Move, bool) {
	if pos == nil || pos.variant != Chess960 || candidate.promo != NoPieceType {
		return Move{}, false
	}
	kingFrom := candidate.s1
	rookFrom := candidate.s2

	var found Move
	match := false
	visitLegalMoves(pos, generateLegalAnnotated, func(m Move) bool {
		if !m.HasTag(KingSideCastle) && !m.HasTag(QueenSideCastle) {
			return false
		}
		if m.s1 != kingFrom {
			return false
		}
		rf, _ := castleRookMove(&pos.board, m, castleKingColor(kingFrom))
		if rf != rookFrom {
			return false
		}
		if m.HasTag(KingSideCastle) && rookFrom.File() <= kingFrom.File() {
			return false
		}
		if m.HasTag(QueenSideCastle) && rookFrom.File() >= kingFrom.File() {
			return false
		}
		found = m
		match = true
		return true
	})
	return found, match
}

// algebraicNotation (or Standard Algebraic notation) is the
// official chess notation used by FIDE. Examples: e4, e5,
// O-O (short castling), e8=Q (promotion).
type algebraicNotation struct{}

// String implements the fmt.Stringer interface and returns
// the notation's name.
func (algebraicNotation) String() string {
	return "Algebraic notation"
}

// Encode implements the encoder interface.
func (algebraicNotation) Encode(pos *Position, m Move) string {
	// Null move: emit "Z0" (ChessBase / Scid convention).
	if m.HasTag(Null) {
		return "Z0"
	}
	// Handle castling without builder
	checkChar := getCheckChar(pos, m)
	if m.HasTag(KingSideCastle) {
		return castleKS + checkChar
	}
	if m.HasTag(QueenSideCastle) {
		return castleQS + checkChar
	}

	// Get a string builder from the pool
	sb := getStringBuilder()
	sb.Reset()
	defer stringPool.Put(sb)

	p := pos.Board().Piece(m.From())
	if pChar := pieceTypeChar(p.Type()); pChar != "" {
		sb.WriteString(pChar)
	}

	if s1Str := formS1(pos, m); s1Str != "" {
		sb.WriteString(s1Str)
	}

	if m.HasTag(Capture) || m.HasTag(EnPassant) {
		if p.Type() == Pawn && sb.Len() == 0 {
			sb.WriteString(m.s1.File().String())
		}
		sb.WriteString(captureStr)
	}

	sb.WriteString(m.s2.String())

	if m.promo != NoPieceType {
		sb.WriteString(equalStr)
		sb.WriteString(pieceTypeChar(m.promo))
	}

	sb.WriteString(getCheckChar(pos, m))
	return sb.String()
}

// algebraicNotationParts parses a move string into its components.
func algebraicNotationParts(s string) (moveComponents, error) {
	submatches := pgnRegex.FindStringSubmatch(s)
	if len(submatches) == 0 {
		return emptyComponents, fmt.Errorf("chess: invalid algebraic notation %s", s)
	}

	// Return struct instead of multiple returns
	return moveComponents{
		piece:      submatches[1],
		originFile: submatches[2],
		originRank: submatches[3],
		capture:    submatches[4],
		file:       submatches[5],
		rank:       submatches[6],
		promotes:   submatches[7],
		castles:    submatches[8],
	}, nil
}

// decodeSANText parses a SAN string and resolves it to a legal move.
// The canonical flag controls disambiguation strictness: true rejects
// redundant disambiguation (strict SAN), false accepts it (PGN import).
func decodeSANText(pos *Position, s string, canonical bool) (Move, error) {
	switch s {
	case "Z0", "Z1", "--", "@@":
		return NewNullMove(), nil
	}

	components, err := algebraicNotationParts(s)
	if err != nil {
		return Move{}, err
	}

	dest := NoSquare
	if components.file != "" && components.rank != "" {
		dest = squareFromFileRank(components.file[0], components.rank[0])
	}

	return resolveSANMove(pos, sanMoveData{
		castle:     components.castles,
		piece:      algebraicPieceType(components.piece),
		originFile: components.originFile,
		originRank: components.originRank,
		dest:       dest,
		capture:    components.capture != "",
		promotion:  algebraicPromotion(components.promotes),
		canonical:  canonical,
	})
}

func algebraicPieceType(piece string) PieceType {
	switch piece {
	case kingStr:
		return King
	case queenStr:
		return Queen
	case rookStr:
		return Rook
	case bishopStr:
		return Bishop
	case knightStr:
		return Knight
	default:
		return Pawn
	}
}

func algebraicPromotion(promotes string) PieceType {
	if len(promotes) != 2 || promotes[0] != '=' {
		return NoPieceType
	}
	return algebraicPieceType(promotes[1:])
}

// longAlgebraicNotation is a fully expanded version of
// algebraic notation in which the starting and ending
// squares are specified.
// Examples: e2e4, Rd3xd7, O-O (short castling), e7e8=Q (promotion).
type longAlgebraicNotation struct{}

// String implements the fmt.Stringer interface and returns
// the notation's name.
func (longAlgebraicNotation) String() string {
	return "Long Algebraic notation"
}

// Encode implements the encoder interface.
func (longAlgebraicNotation) Encode(pos *Position, m Move) string {
	// Null move: emit "0000" (UCI / long-algebraic convention).
	if m.HasTag(Null) {
		return "0000"
	}
	checkChar := getCheckChar(pos, m)
	if m.HasTag(KingSideCastle) {
		return "O-O" + checkChar
	} else if m.HasTag(QueenSideCastle) {
		return "O-O-O" + checkChar
	}
	p := pos.Board().Piece(m.From())
	pChar := pieceTypeChar(p.Type())
	s1Str := m.s1.String()
	capChar := ""
	if m.HasTag(Capture) || m.HasTag(EnPassant) {
		capChar = "x"
		if p.Type() == Pawn && s1Str == "" {
			capChar = m.s1.File().String() + "x"
		}
	}
	promoText := charForPromo(m.promo)
	return pChar + s1Str + capChar + m.s2.String() + promoText + checkChar
}

// Decode implements the decoder interface.
func (longAlgebraicNotation) Decode(pos *Position, s string) (Move, error) {
	// "0000" is the UCI / long-algebraic spelling for a null move; the
	// algebraic decoder doesn't recognise it.
	if s == "0000" {
		return NewNullMove(), nil
	}
	// The origin square is part of the notation, not a disambiguation that
	// strict SAN would reject as redundant. Text without a full origin keeps
	// the strict SAN rules, so an ambiguous move is still an error.
	_, err := decodeRawLongAlgebraic(s)
	hasOrigin := err == nil
	return decodeSANText(pos, s, !hasOrigin)
}

func getCheckChar(pos *Position, move Move) string {
	if !move.HasTag(Check) {
		return ""
	}
	nextPos := pos.Update(move)
	if nextPos.Method() == Checkmate {
		return mateStr
	}
	return checkStr
}

func formS1(pos *Position, m Move) string {
	p := pos.board.Piece(m.s1)
	if p.Type() == Pawn {
		return ""
	}

	var (
		disambiguationNeeded bool
		otherOnSameFile      bool
		otherOnSameRank      bool
	)

	// Use a string builder from the pool
	sb := getStringBuilder()
	sb.Reset()
	defer stringPool.Put(sb)

	for _, mv := range pos.legalMovesCached() {
		if mv.s1 == m.s1 || mv.s2 != m.s2 {
			continue
		}
		if p != pos.board.Piece(mv.s1) {
			continue
		}
		disambiguationNeeded = true
		if mv.s1.File() == m.s1.File() {
			otherOnSameFile = true
		}
		if mv.s1.Rank() == m.s1.Rank() {
			otherOnSameRank = true
		}
	}

	// SAN disambiguation rules (FIDE):
	//   * If no other same-type piece can move to s2, no disambiguation needed.
	//   * If file alone disambiguates, emit the file.
	//   * Otherwise (file shared with another same-target piece), emit the rank.
	//   * If three or more pieces share the same file, emit both.
	if !disambiguationNeeded {
		return ""
	}
	if !otherOnSameFile {
		sb.WriteByte(m.s1.File().Byte())
		return sb.String()
	}
	if otherOnSameRank {
		// Three or more same-file pieces: emit both file and rank.
		sb.WriteByte(m.s1.File().Byte())
	}
	sb.WriteByte(m.s1.Rank().Byte())
	return sb.String()
}

func charForPromo(p PieceType) string {
	c := pieceTypeChar(p)
	if c != "" {
		c = "=" + c
	}
	return c
}
