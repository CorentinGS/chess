package chess_test

import (
	"errors"
	"testing"

	"github.com/corentings/chess/v3"
)

func TestMoveTextCodecZeroValueIsStrictSAN(t *testing.T) {
	var zero chess.MoveTextCodec

	if zero != chess.SAN() {
		t.Fatalf("zero MoveTextCodec = %#v, want SAN()", zero)
	}
	if got := zero.Format(); got != chess.MoveTextFormatSAN {
		t.Fatalf("zero Format() = %v, want %v", got, chess.MoveTextFormatSAN)
	}
	if got := zero.Policy(); got != chess.MoveTextPolicyStrict {
		t.Fatalf("zero Policy() = %v, want %v", got, chess.MoveTextPolicyStrict)
	}
	if got := zero.String(); got != "SAN" {
		t.Fatalf("zero String() = %q, want %q", got, "SAN")
	}
}

func TestMoveTextCodecConstructors(t *testing.T) {
	tests := []struct {
		name       string
		codec      chess.MoveTextCodec
		wantFormat chess.MoveTextFormat
		wantPolicy chess.MoveTextPolicy
		wantString string
	}{
		{
			name:       "SAN",
			codec:      chess.SAN(),
			wantFormat: chess.MoveTextFormatSAN,
			wantPolicy: chess.MoveTextPolicyStrict,
			wantString: "SAN",
		},
		{
			name:       "PGN import SAN",
			codec:      chess.PGNImportSAN(),
			wantFormat: chess.MoveTextFormatSAN,
			wantPolicy: chess.MoveTextPolicyPGNImport,
			wantString: "PGNImportSAN",
		},
		{
			name:       "long algebraic",
			codec:      chess.LongAlgebraic(),
			wantFormat: chess.MoveTextFormatLongAlgebraic,
			wantPolicy: chess.MoveTextPolicyStrict,
			wantString: "LongAlgebraic",
		},
		{
			name:       "UCI",
			codec:      chess.UCI(),
			wantFormat: chess.MoveTextFormatUCI,
			wantPolicy: chess.MoveTextPolicyStrict,
			wantString: "UCI",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := tt.codec.Format(); got != tt.wantFormat {
				t.Fatalf("Format() = %v, want %v", got, tt.wantFormat)
			}
			if got := tt.codec.Policy(); got != tt.wantPolicy {
				t.Fatalf("Policy() = %v, want %v", got, tt.wantPolicy)
			}
			if got := tt.codec.String(); got != tt.wantString {
				t.Fatalf("String() = %q, want %q", got, tt.wantString)
			}
		})
	}
}

func TestMoveTextCodecSANEncodeDecode(t *testing.T) {
	pos := chess.StartingPosition()
	rawMove, err := chess.UCI().DecodeRaw("e2e4")
	if err != nil {
		t.Fatalf("DecodeRaw() error = %v", err)
	}
	staleMove := rawMove.Move()

	encoded, err := chess.SAN().Encode(pos, staleMove)
	if err != nil {
		t.Fatalf("Encode() error = %v", err)
	}
	if encoded != "e4" {
		t.Fatalf("Encode() = %q, want %q", encoded, "e4")
	}

	decoded, err := chess.SAN().Decode(pos, encoded)
	if err != nil {
		t.Fatalf("Decode() error = %v", err)
	}
	if decoded != staleMove {
		t.Fatalf("Decode() = %v, want %v", decoded, staleMove)
	}
}

func TestMoveTextCodecRequiresPositionForResolution(t *testing.T) {
	_, err := chess.SAN().Decode(nil, "e4")
	if !errors.Is(err, chess.ErrMoveTextMissingPosition) {
		t.Fatalf("Decode(nil) error = %v, want ErrMoveTextMissingPosition", err)
	}
}

func TestMoveTextCodecDecodeRejectsIllegalCoordinateMove(t *testing.T) {
	_, err := chess.UCI().Decode(chess.StartingPosition(), "e2e5")
	if !errors.Is(err, chess.ErrInvalidMoveText) {
		t.Fatalf("UCI Decode() error = %v, want ErrInvalidMoveText", err)
	}
}

func TestPGNImportSANCodecAcceptsMissingPromotionEquals(t *testing.T) {
	opt, err := chess.FEN("6k1/4P3/8/8/8/8/8/4K3 w - - 0 1")
	if err != nil {
		t.Fatalf("FEN() error = %v", err)
	}
	pos := chess.NewGame(opt).Position()

	if _, err := chess.SAN().Decode(pos, "e8Q"); !errors.Is(err, chess.ErrInvalidMoveText) {
		t.Fatalf("strict SAN Decode() error = %v, want ErrInvalidMoveText", err)
	}

	move, err := chess.PGNImportSAN().Decode(pos, "e8Q")
	if err != nil {
		t.Fatalf("PGNImportSAN Decode() error = %v", err)
	}
	encoded, err := chess.SAN().Encode(pos, move)
	if err != nil {
		t.Fatalf("Encode() error = %v", err)
	}
	if encoded != "e8=Q+" {
		t.Fatalf("canonical SAN = %q, want %q", encoded, "e8=Q+")
	}
}

func TestMoveTextCodecDecodeRaw(t *testing.T) {
	rawUCI, err := chess.UCI().DecodeRaw("e7e8q")
	if err != nil {
		t.Fatalf("UCI DecodeRaw() error = %v", err)
	}
	if rawUCI.From() != chess.E7 || rawUCI.To() != chess.E8 || rawUCI.Promotion() != chess.Queen {
		t.Fatalf("UCI DecodeRaw() = %v-%v %v, want e7-e8 Queen", rawUCI.From(), rawUCI.To(), rawUCI.Promotion())
	}

	rawLong, err := chess.LongAlgebraic().DecodeRaw("Ne2xf4")
	if err != nil {
		t.Fatalf("LongAlgebraic DecodeRaw() error = %v", err)
	}
	if rawLong.From() != chess.E2 || rawLong.To() != chess.F4 || rawLong.Promotion() != chess.NoPieceType {
		t.Fatalf("LongAlgebraic DecodeRaw() = %v-%v %v, want e2-f4 no promotion", rawLong.From(), rawLong.To(), rawLong.Promotion())
	}

	_, err = chess.SAN().DecodeRaw("Nf3")
	if !errors.Is(err, chess.ErrMoveTextUnsupportedRawDecode) {
		t.Fatalf("SAN DecodeRaw() error = %v, want ErrMoveTextUnsupportedRawDecode", err)
	}
}

// Every codec must read back the text it writes.
func TestMoveTextCodec_RoundTrip(t *testing.T) {
	fens := []string{
		"rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1",
		// Captures, castling, en passant and promotions.
		"r1n1k2r/pP1pqpb1/b3pnp1/2pPN3/1p2P3/2N2Q1p/PP1BBPPP/R3K2R w KQkq c6 0 2",
		"r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R b KQkq - 0 1",
		// Queens that need their file, their rank or both to be told apart.
		"7k/8/8/8/4Q2Q/8/8/K6Q w - - 0 1",
	}
	for _, codec := range []chess.MoveTextCodec{chess.SAN(), chess.PGNImportSAN(), chess.LongAlgebraic(), chess.UCI()} {
		t.Run(codec.String(), func(t *testing.T) {
			for _, fen := range fens {
				pos, err := chess.ParseFEN(fen)
				if err != nil {
					t.Fatal(err)
				}
				for _, move := range pos.LegalMoves() {
					text, err := codec.Encode(pos, move)
					if err != nil {
						t.Fatalf("Encode(%v): %v", move, err)
					}
					got, err := codec.Decode(pos, text)
					if err != nil {
						t.Errorf("Decode(%q) in %s: %v", text, fen, err)
					} else if got != move {
						t.Errorf("Decode(%q) = %v, want %v", text, got, move)
					}
				}
			}
		})
	}
}

func TestLongAlgebraic_DecodeRejects(t *testing.T) {
	const twoKnights = "4k3/8/8/8/8/5N2/8/1N2K3 w - - 0 1"
	tests := []struct {
		name, fen, text string
	}{
		{"ambiguous without origin", twoKnights, "Nd2"},
		{"wrong origin", twoKnights, "Nc3d2"},
		{"illegal destination", twoKnights, "Nb1b2"},
		{"capture on empty square", twoKnights, "Nb1xd2"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			pos, err := chess.ParseFEN(tt.fen)
			if err != nil {
				t.Fatal(err)
			}
			if move, err := chess.LongAlgebraic().Decode(pos, tt.text); !errors.Is(err, chess.ErrIllegalMove) {
				t.Errorf("Decode(%q) = %v, %v, want ErrIllegalMove", tt.text, move, err)
			}
		})
	}
}
