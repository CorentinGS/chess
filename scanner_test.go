package chess

import (
	"errors"
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func TestScanner(t *testing.T) {
	file, err := os.Open(filepath.Join("fixtures/pgns", "multi_game.pgn"))
	if err != nil {
		t.Fatalf("Failed to open fixture file: %v", err)
	}
	defer file.Close()

	scanner := NewScanner(file)

	// Test first game
	game, err := scanner.ScanGame()
	if err != nil {
		t.Fatalf("Failed to read first game: %v", err)
	}

	tokens, err := TokenizeGame(game)
	if err != nil {
		t.Fatalf("Failed to tokenize first game: %v", err)
	}

	expectedFirstGame := []struct {
		typ   TokenType
		value string
	}{
		{TagStart, "["},
		{TagKey, "Event"},
		{TagValue, "Example"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "Site"},
		{TagValue, "Internet"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "Date"},
		{TagValue, "2023.12.06"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "Round"},
		{TagValue, "1"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "White"},
		{TagValue, "Player1"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "Black"},
		{TagValue, "Player2"},
		{TagEnd, "]"},
		{TagStart, "["},
		{TagKey, "Result"},
		{TagValue, "1-0"},
		{TagEnd, "]"},
		{MoveNumber, "1"},
		{DOT, "."},
		{SQUARE, "e4"},
		{SQUARE, "e5"},
		{MoveNumber, "2"},
		{DOT, "."},
		{PIECE, "N"},
		{SQUARE, "f3"},
		{PIECE, "N"},
		{SQUARE, "c6"},
		{MoveNumber, "3"},
		{DOT, "."},
		{PIECE, "B"},
		{SQUARE, "b5"},
		{CommentStart, "{"},
		{COMMENT, "This is the Ruy Lopez."},
		{CommentEnd, "}"},
		{MoveNumber, "3"},
		{ELLIPSIS, "..."},
		{SQUARE, "a6"},
		{RESULT, "1-0"},
	}

	if len(tokens) != len(expectedFirstGame) {
		t.Errorf("Expected %d tokens, got %d", len(expectedFirstGame), len(tokens))
		return
	}

	for i, expected := range expectedFirstGame {
		if i >= len(tokens) {
			t.Errorf("Missing token at position %d, expected {%v, %q}", i, expected.typ, expected.value)
			continue
		}

		if tokens[i].Type != expected.typ || tokens[i].Value != expected.value {
			t.Errorf("Token %d - Expected {%v, %q}, got {%v, %q}",
				i, expected.typ, expected.value, tokens[i].Type, tokens[i].Value)
		}
	}

	// Test second game (if exists)
	_, err = scanner.ScanGame()
	if err != nil && !errors.Is(err, io.EOF) {
		t.Errorf("Unexpected error reading second game: %v", err)
	}

	// Test HasNext functionality by counting games
	file.Seek(0, 0) // Reset file to beginning
	scanner = NewScanner(file)

	var gameCount int
	for scanner.HasNext() {
		game, err := scanner.ScanGame()
		if err != nil {
			t.Fatalf("Error reading game %d: %v", gameCount+1, err)
		}

		tokens, err = TokenizeGame(game)
		if err != nil {
			t.Fatalf("Error tokenizing game %d: %v", gameCount+1, err)
		}

		if len(tokens) == 0 {
			t.Errorf("Game %d has no tokens", gameCount+1)
		}

		gameCount++
	}

	expectedGames := 4
	if gameCount != expectedGames {
		t.Errorf("Expected %d games, got %d", expectedGames, gameCount)
	}
}

func TestScannerEmptyFile(t *testing.T) {
	tmpfile, err := os.CreateTemp("", "empty.pgn")
	if err != nil {
		t.Fatalf("Failed to create temp file: %v", err)
	}
	defer os.Remove(tmpfile.Name())
	defer tmpfile.Close()

	scanner := NewScanner(tmpfile)

	if scanner.HasNext() {
		t.Error("Expected HasNext() to return false for empty file")
	}

	game, err := scanner.ScanGame()
	if !errors.Is(err, io.EOF) {
		t.Errorf("Expected EOF error for empty file, got %v", err)
	}
	if game != nil {
		t.Error("Expected nil game for empty file")
	}
}

func TestScannerMultipleTaglessGames(t *testing.T) {
	tests := []struct {
		name  string
		games []string
	}{
		{
			name:  "blank line between games without results",
			games: []string{"1. e4 e6", "1. e4 e5"},
		},
		{
			name:  "result marker before next game",
			games: []string{"1. e4 e6 *", "1. e4 e5 *"},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			scanner := NewScanner(strings.NewReader(strings.Join(tt.games, "\n\n")))

			for i, want := range tt.games {
				if !scanner.HasNext() {
					t.Fatalf("expected game %d, scanner stopped early", i+1)
				}

				got, err := scanner.ScanGame()
				if err != nil {
					t.Fatalf("failed to scan game %d: %v", i+1, err)
				}
				if got.Raw != want {
					t.Errorf("game %d = %q, want %q", i+1, got.Raw, want)
				}
			}

			if scanner.HasNext() {
				t.Fatal("scanner returned more games than expected")
			}
		})
	}
}

func TestSequentialProcessing(t *testing.T) {
	file, err := os.Open(filepath.Join("fixtures/pgns", "multi_game.pgn"))
	if err != nil {
		t.Fatalf("Failed to open fixture file: %v", err)
	}
	defer file.Close()

	scanner := NewScanner(file)
	var games []*GameScanned
	var allTokens [][]Token

	// Read all games using ScanGame in a loop
	for {
		game, err := scanner.ScanGame()
		if errors.Is(err, io.EOF) {
			break
		}
		if err != nil {
			t.Fatalf("Failed to scan game: %v", err)
		}
		games = append(games, game)

		tokens, err := TokenizeGame(game)
		if err != nil {
			t.Fatalf("Failed to tokenize game: %v", err)
		}
		allTokens = append(allTokens, tokens)
	}

	if len(games) != 4 {
		t.Errorf("Expected 4 games, got %d", len(games))
	}

	for i, tokens := range allTokens {
		if len(tokens) == 0 {
			t.Errorf("Game %d has no tokens", i+1)
		}
	}
}

// Additional test to verify HasNext doesn't consume games.
func TestHasNextDoesntConsume(t *testing.T) {
	file, err := os.Open(filepath.Join("fixtures/pgns", "multi_game.pgn"))
	if err != nil {
		t.Fatalf("Failed to open fixture file: %v", err)
	}
	defer file.Close()

	scanner := NewScanner(file)

	// Call HasNext multiple times
	for i := range 3 {
		if !scanner.HasNext() {
			t.Errorf("Expected HasNext() to return true on call %d", i+1)
		}
	}

	// Should still be able to read the first game
	game, err := scanner.ScanGame()
	if err != nil {
		t.Fatalf("Failed to read first game after HasNext calls: %v", err)
	}

	tokens, err := TokenizeGame(game)
	if err != nil {
		t.Fatalf("Failed to tokenize first game: %v", err)
	}

	if len(tokens) == 0 {
		t.Error("First game has no tokens after multiple HasNext calls")
	}
}

func validateExpand(t *testing.T, scanner *Scanner, expectedLastLines []string,
	expectedFinalPos []string,
) {
	count := 0
	for scanner.HasNext() {
		game, err := scanner.ParseNext()
		if err != nil {
			t.Fatalf("fail to parse game %v: %s", count+1, err.Error())
		}

		if game == nil {
			t.Fatalf("game is nil")
		}
		if count >= len(expectedLastLines) {
			t.Fatalf("expected %v games but found at least %v",
				len(expectedLastLines), count+1)
		}
		lines := strings.Split(game.String(), "\n")
		if len(lines) == 0 {
			t.Fatalf("split game %v output blank", count+1)
		}

		lastLine := lines[len(lines)-1]
		if lastLine != expectedLastLines[count] {
			t.Errorf("game output not correct\n\tExpected:'%v'\n\tGot:     '%v'\n",
				expectedLastLines[count], lastLine)
		}
		fen := game.Position().XFENString()
		if fen != expectedFinalPos[count] {
			t.Errorf("game position not correct\n\tExpected:'%v'\n\tGot:     '%v'\n",
				expectedFinalPos[count], fen)
		}
		count++
	}

	if count != len(expectedLastLines) {
		t.Fatalf("expected %v games but found only %v",
			len(expectedLastLines), count)
	}
}

func TestScannerExpand(t *testing.T) {
	expectedLastLines := []string{
		"1. e4 e5 2. Nf3 Nc6 3. d4 exd4 4. Nxd4 *",
		"1. e4 e5 2. Nc3 Nf6 3. f4 *",
		"1. e4 d6 2. d4 Nf6 3. Nc3 e5 4. dxe5 dxe5 5. Qxd8+ Kxd8 *",
		"1. e4 d6 2. d4 Nf6 3. Nc3 e5 4. Nf3 Nbd7 *",
		"1. e3 e5 *",
	}
	expectedFinalPos := []string{
		"r1bqkbnr/pppp1ppp/2n5/8/3NP3/8/PPP2PPP/RNBQKB1R b KQkq - 0 4",
		"rnbqkb1r/pppp1ppp/5n2/4p3/4PP2/2N5/PPPP2PP/R1BQKBNR b KQkq - 0 3",
		"rnbk1b1r/ppp2ppp/5n2/4p3/4P3/2N5/PPP2PPP/R1B1KBNR w KQ - 0 6",
		"r1bqkb1r/pppn1ppp/3p1n2/4p3/3PP3/2N2N2/PPP2PPP/R1BQKB1R w KQkq - 2 5",
		"rnbqkbnr/pppp1ppp/8/4p3/8/4P3/PPPP1PPP/RNBQKBNR w KQkq - 0 2",
	}

	pgn := mustParsePGN("fixtures/pgns/variations.pgn")
	reader := strings.NewReader(pgn)
	scanner := NewScanner(reader, WithExpandVariations())
	validateExpand(t, scanner, expectedLastLines, expectedFinalPos)
}

func TestScannerNoExpand(t *testing.T) {
	expectedLastLines := []string{
		"1. e4 (1. e3 e5) 1... e5 (1... d6 2. d4 Nf6 3. Nc3 e5 4. dxe5 (4. Nf3 Nbd7) 4... dxe5 5. Qxd8+ Kxd8) 2. Nf3 (2. Nc3 Nf6 3. f4) 2... Nc6 3. d4 exd4 4. Nxd4 *",
	}
	expectedFinalPos := []string{
		"r1bqkbnr/pppp1ppp/2n5/8/3NP3/8/PPP2PPP/RNBQKB1R b KQkq - 0 4",
	}

	pgn := mustParsePGN("fixtures/pgns/variations.pgn")
	reader := strings.NewReader(pgn)
	scanner := NewScanner(reader)
	validateExpand(t, scanner, expectedLastLines, expectedFinalPos)
}

func TestScannerMultiFromPosNoExpand(t *testing.T) {
	expectedLastLines := []string{
		"1. d4 d5 2. c4 c6 { [%eval 0.21]} *",
		"3. Nf3 (3. Nc3 Nf6 4. Nf3) 3... Nf6 4. Nc3 { [%eval 0.16]} *",
		"4... a6 { [%eval 0.19]} *",
		"5. cxd5 (5. e3 e6 6. cxd5 cxd5) 5... cxd5 6. e3 e6 { [%eval 0.11]} *",
	}
	expectedFinalPos := []string{
		"rnbqkbnr/pp2pppp/2p5/3p4/2PP4/8/PP2PPPP/RNBQKBNR w KQkq - 0 3",
		"rnbqkb1r/pp2pppp/2p2n2/3p4/2PP4/2N2N2/PP2PPPP/R1BQKB1R b KQkq - 3 4",
		"rnbqkb1r/1p2pppp/p1p2n2/3p4/2PP4/2N2N2/PP2PPPP/R1BQKB1R w KQkq - 0 5",
		"rnbqkb1r/1p3ppp/p3pn2/3p4/3P4/2N1PN2/PP3PPP/R1BQKB1R w KQkq - 0 7",
	}

	pgn := mustParsePGN("fixtures/pgns/multi_frompos_games.pgn")
	reader := strings.NewReader(pgn)
	scanner := NewScanner(reader)
	validateExpand(t, scanner, expectedLastLines, expectedFinalPos)
}

func TestEscapedQuoteInTagValue(t *testing.T) {
	const escapedQuoteGame = `[Event "Internet Section 08A g/8'+2\""]
[Site "Dos Hermanas"]
[Date "2004.03.08"]
[Round "6"]
[White "Di Berardino, Diego Rafael"]
[Black "Mar, Fernando"]
[Result "1/2-1/2"]
[ECO "B96"]

1. e4 c5 2. Nf3 1/2-1/2
`

	scanner := NewScanner(strings.NewReader(escapedQuoteGame))
	if !scanner.HasNext() {
		t.Fatal("scanner should report one game")
	}
	game, err := scanner.ParseNext()
	if err != nil {
		t.Fatalf("BUG: parser rejects spec-legal escaped quote in tag value: %v", err)
	}

	// The in-memory value should contain a literal double quote.
	if game.GetTagPair("Event") != `Internet Section 08A g/8'+2"` {
		t.Fatalf("expected unescaped quote in tag value, got %q", game.GetTagPair("Event"))
	}

	// Round-trip: String() must emit the escaped form again.
	pgn := game.String()
	if !strings.Contains(pgn, `[Event "Internet Section 08A g/8'+2\""]`) {
		t.Fatalf("round-trip PGN does not contain escaped quote: %s", pgn)
	}
}

func TestScannerLastError(t *testing.T) {
	const pgn = `[Event "one"]

1. e4 e5 1-0
`

	scanner := NewScanner(strings.NewReader(pgn))
	if err := scanner.LastError(); err != nil {
		t.Fatalf("LastError on a fresh scanner = %v, want nil", err)
	}
	if !scanner.HasNext() {
		t.Fatal("scanner should report one game")
	}
	if _, err := scanner.ParseNext(); err != nil {
		t.Fatalf("ParseNext error: %v", err)
	}
	if err := scanner.LastError(); err != nil {
		t.Fatalf("LastError after a successful scan = %v, want nil", err)
	}
}

// oversizedGamePGN returns a single game larger than bufio's default 64 KiB
// token limit.
func oversizedGamePGN() string {
	var b strings.Builder
	b.WriteString("[Event \"big\"]\n\n1. e4 {")
	for b.Len() < 128*1024 {
		b.WriteString("x")
	}
	b.WriteString("} e5 1-0\n")

	return b.String()
}

func TestScannerLastErrorReportsReadFailure(t *testing.T) {
	// A single game larger than the scanner's token limit cannot be read.
	scanner := NewScanner(strings.NewReader(oversizedGamePGN()))
	if scanner.HasNext() {
		t.Fatal("HasNext should fail on a game larger than the token limit")
	}
	if scanner.LastError() == nil {
		t.Fatal("LastError should report the read failure")
	}
}

func TestScannerBufferSizeAllowsLargeGames(t *testing.T) {
	// A game larger than bufio's default 64 KiB token limit is rejected
	// unless the buffer size is raised.
	small := NewScanner(strings.NewReader(oversizedGamePGN()))
	if small.HasNext() {
		t.Fatal("HasNext should fail on a game larger than the default token limit")
	}

	large := NewScanner(strings.NewReader(oversizedGamePGN()), WithScannerBufferSize(1024*1024))
	if !large.HasNext() {
		t.Fatal("HasNext should succeed once the buffer size allows the game")
	}
	game, err := large.ParseNext()
	if err != nil {
		t.Fatalf("ParseNext error: %v", err)
	}
	if game.GetTagPair("Event") != "big" {
		t.Fatalf("Event tag = %q, want %q", game.GetTagPair("Event"), "big")
	}
}

// A tagless game preceded by a comment that contains a '1' must not be dropped,
// and input without any tag or "1." at line start must not panic.
func TestScannerTaglessGameAfterLeadingComment(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  []string
	}{
		{
			name:  "semicolon comment with digit",
			input: "; Round 1 of the match\n1. e4 e5 2. Nf3 *\n",
			want:  []string{"1. e4 e5 2. Nf3 *"},
		},
		{
			name:  "brace comment with digit",
			input: "{ Round 1 }\n1. e4 e5 2. Nf3 *\n",
			want:  []string{"1. e4 e5 2. Nf3 *"},
		},
		{
			name:  "digit at end of input without a game",
			input: "{ note 1",
			want:  nil,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			scanner := NewScanner(strings.NewReader(tt.input))

			var got []string
			for scanner.HasNext() {
				game, err := scanner.ScanGame()
				if err != nil {
					t.Fatalf("failed to scan game: %v", err)
				}
				got = append(got, game.Raw)
			}
			if err := scanner.LastError(); err != nil {
				t.Fatalf("unexpected scanner error: %v", err)
			}
			if len(got) != len(tt.want) {
				t.Fatalf("got %d games %q, want %d games %q", len(got), got, len(tt.want), tt.want)
			}
			for i := range got {
				if got[i] != tt.want[i] {
					t.Errorf("game %d = %q, want %q", i+1, got[i], tt.want[i])
				}
			}
		})
	}
}
