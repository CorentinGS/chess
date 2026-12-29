![chess: a Go chess library](assets/banner.png)

# Chess — Go (Golang) chess library

[![pkg.go.dev](https://pkg.go.dev/badge/github.com/corentings/chess/v3.svg)](https://pkg.go.dev/github.com/corentings/chess/v3)
[![Go Report Card](https://goreportcard.com/badge/corentings/chess)](https://goreportcard.com/report/corentings/chess)
[![License](http://img.shields.io/badge/license-mit-blue.svg?style=flat-square)](https://raw.githubusercontent.com/corentings/chess/master/LICENSE)
[![codecov](https://codecov.io/gh/corentings/chess/branch/main/graph/badge.svg)](https://codecov.io/gh/corentings/chess)
[![CI](https://github.com/corentings/chess/actions/workflows/ci.yaml/badge.svg)](https://github.com/corentings/chess/actions/workflows/ci.yaml)
[![Go Version](https://img.shields.io/github/go-mod/go-version/corentings/chess)](https://golang.org/doc/devel/release.html)

> A fast, well-tested Go chess library for move generation, PGN/FEN, UCI/Stockfish,
> opening books, and board image generation.

## Features

- Legal **move generation** via [bitboards](https://chessprogramming.org/Bitboards)
- **PGN** encode/decode, plus a streaming **PGNDecoder** for large game databases
- **FEN** encode/decode for board positions
- **Chess960** (Fischer Random): all 960 starting positions, castling, FEN, PGN, and UCI
- **UCI** client to drive engines like [Stockfish](https://stockfishchess.org/)
- **Opening** classification (ECO — Encyclopaedia of Chess Openings)
- **Polyglot** opening books
- Board **image generation**: SVG and animated GIF
- **Notations**: Algebraic (SAN), Long Algebraic, and UCI
- Checkmate, stalemate, repetition, and draw detection
- **Variations** support in the move tree
- `Unsafe*` fast-path APIs for performance-critical paths

## Table of Contents

- [Introduction](#introduction)
- [Recent Updates](#recent-updates)
- [Why I Forked](#why-i-forked)
- [Credits](#credits)
- [Disclaimer](#disclaimer)
- [Contributions](#contributions)
- [Repo Structure](#repo-structure)
- [Installation](#installation)
- [Usage](#usage)
  - [Example Random Game](#example-random-game)
  - [Example Stockfish v. Stockfish](#example-stockfish-v-stockfish)
  - [Movement](#movement)
  - [Outcome](#outcome)
  - [PGN](#pgn)
  - [FEN](#fen)
  - [Move Text Codecs](#move-text-codecs)
  - [Moves](#moves)
- [Perft](#perft)
- [Move Tree](#move-tree)
- [Performance](#performance)
  - [Benchmarks](#benchmarks)

## Introduction

**chess** is a set of go packages which provide common chess utilities such as move generation, turn management,
checkmate detection, PGN encoding, UCI interoperability, image generation, opening book exploration, and others. It is
well tested and optimized for performance.

![Chess board rendered from the starting position by the Go chess library](example.png)

## Recent Updates

**v3 is in beta**: its API can still change before v3.0.0. v2 is the stable version. The main changes since v2 are:

- `Move` is a small value; the `MoveTree` holds variations, comments, and NAGs.
- Chess960 support in FEN, PGN, move generation, and UCI.
- Streaming PGN decoding with `PGNGames`, `PGNRecords`, and `PGNEvents`.
- Built-in `Perft` and `Divide`, public bitboards, and attack queries.
- Polyglot books in their own `polyglot` package.

See [CHANGELOG.md](CHANGELOG.md) for every change and [MIGRATION.md](MIGRATION.md) to upgrade from v2.

## Why I Forked

I forked the original ![notnil/chess](https://github.com/notnil/chess)  package for several reasons:

- Update Rate: The original package was not being updated at the pace I needed for my projects.
- Pending PRs: There were numerous pull requests that needed to be merged to make the package production-ready for my
  work.
- Performance and Allocations: I wanted to improve overall performance and reduce memory allocations.
- Customization: I had specific changes in mind that would not be easily integrated into the original package.

## Credits

I want to extend my gratitude to the original author of notnil/chess for their amazing work.
This fork is not intended to steal or replace their work but to build upon it, providing an alternative for the
open-source community and allowing for faster development.

## Disclaimer

**Breaking Changes**: v3 is a major release with API changes that are not backward compatible with v2. See the
[MIGRATION.md](MIGRATION.md) guide for a detailed list of breaking changes and how to update your code.

**Maintenance**: This package is primarily maintained for my current work and projects.
It is shared as a respect for the original work and to contribute to the community. My main focus is:

- Rewriting code to reduce allocations
- Replacing strings with more efficient data structures where possible
- Improving performance
- Expanding test coverage and benchmarks
- Rewriting the parser for better performance and more features
    - Potential major changes to the game representation to support variations

## Contributions

I am open to suggestions, pull requests, and contributions from anyone interested in improving this library.
If you have ideas or want to help make this package more robust and widely usable, please feel free to:

- Open issues for bugs or feature requests
- Submit pull requests with improvements or fixes
- Contact me directly for discussions or ideas

## Repo Structure

| Package     | Docs Link                                     | Description                                                                            |
|-------------|-----------------------------------------------|----------------------------------------------------------------------------------------|
| **chess**   | [corentings/chess](README.md)                 | Move generation, serialization / deserialization, turn management, checkmate detection |
| **image**   | [corentings/chess/image](image/README.md)     | SVG and animated GIF chess board image generation                                      |
| **opening** | [corentings/chess/opening](opening/README.md) | Opening book interactivity                                                             |
| **polyglot** | [pkg.go.dev](https://pkg.go.dev/github.com/corentings/chess/v3/polyglot) | Polyglot opening books                                      |
| **uci**     | [corentings/chess/uci](uci/README.md)         | Universal Chess Interface client                                                       |

## Installation

**chess** can be installed using "go get".

```bash
go get -u github.com/corentings/chess/v3
``` 

## Usage

### Example Random Game

```go
package main

import (
	"fmt"
	"math/rand"

	"github.com/corentings/chess/v3"
)

func main() {
	game := chess.NewGame()
	// generate moves until game is over
	for game.Outcome() == chess.NoOutcome {
		// select a random move
		moves := game.LegalMoves()
		move := moves[rand.Intn(len(moves))]
		if _, err := game.Move(move, nil); err != nil {
			panic(err) // Should not happen with valid moves
		}
	}
	// print outcome and game PGN
	fmt.Println(game.Position().Board().Draw())
	fmt.Printf("Game completed. %s by %s.\n", game.Outcome(), game.Method())
	fmt.Println(game.String())
	/*
		Output:

		 A B C D E F G H
		8- - - - - - - -
		7- - - - - - ♚ -
		6- - - - ♗ - - -
		5- - - - - - - -
		4- - - - - - - -
		3♔ - - - - - - -
		2- - - - - - - -
		1- - - - - - - -

		Game completed. 1/2-1/2 by InsufficientMaterial.

		1.Nc3 b6 2.a4 e6 3.d4 Bb7 ...
	*/
}
```

### Example Stockfish v. Stockfish

```go
package main

import (
	"fmt"
	"time"

	"github.com/corentings/chess/v3"
	"github.com/corentings/chess/v3/uci"
)

func main() {
	// set up engine to use stockfish exe
	eng, err := uci.New("stockfish")
	if err != nil {
		panic(err)
	}
	defer eng.Close()
	// initialize uci with new game
	if err := eng.Run(uci.CmdUCI{}, uci.CmdIsReady{}, uci.CmdUCINewGame{}); err != nil {
		panic(err)
	}
	// have stockfish play speed chess against itself (10 msec per move)
	game := chess.NewGame()
	for game.Outcome() == chess.NoOutcome {
		cmdPos := uci.CmdPosition{Position: game.Position()}
		cmdGo := uci.CmdGo{MoveTime: time.Second / 100}
		if err := eng.Run(cmdPos, cmdGo); err != nil {
			panic(err)
		}
		move := eng.SearchResults().BestMove
		if _, err := game.Move(move, nil); err != nil {
			panic(err)
		}
	}
	fmt.Println(game.String())
	// Output: 
	// 1.c4 c5 2.Nf3 e6 3.Nc3 Nc6 4.d4 cxd4 5.Nxd4 Nf6 6.a3 d5 7.cxd5 exd5 8.Bf4 Bc5 9.Ndb5 O-O 10.Nc7 d4 11.Na4 Be7 12.Nxa8 Bf5 13.g3 Qd5 14.f3 Rxa8 15.Bg2 Rd8 16.b4 Qe6 17.Nc5 Bxc5 18.bxc5 Nd5 19.O-O Nc3 20.Qd2 Nxe2+ 21.Kh1 d3 22.Bd6 Qd7 23.Rab1 h6 24.a4 Re8 25.g4 Bg6 26.a5 Ncd4 27.Qb4 Qe6 28.Qxb7 Nc2 29.Qxa7 Ne3 30.Rb8 Nxf1 31.Qb6 d2 32.Rxe8+ Qxe8 33.Qb3 Ne3 34.h3 Bc2 35.Qxc2 Nxc2 36.Kh2 d1=Q 37.h4 Qg1+ 38.Kh3 Ne1 39.h5 Qxg2+ 40.Kh4 Nxf3#  0-1
}
```

### Movement

Chess provides multiple ways of making moves: direct move execution, valid move generation, and notation parsing. All
move methods include proper validation to ensure game correctness.

#### Move Methods

The library offers two move execution methods to balance safety and performance:

**Move()** - Validates moves before execution (recommended for general use):

```go
game := chess.NewGame()
moves := game.LegalMoves()
_, err := game.Move(moves[0], nil)
if err != nil {
	// Handle invalid move error
}
```

**UnsafeMove()** - High-performance move execution without validation:

```go
game := chess.NewGame()
moves := game.LegalMoves()
// Only use when you're certain the move is valid
_, err := game.UnsafeMove(moves[0], nil)
if err != nil {
	// Handle error (should not occur with valid moves)
}
```

**MoveText()** - Validates moves using any notation (recommended for general use):

```go
game := chess.NewGame()
_, err := game.MoveText("e4", chess.SAN(), nil)
if err != nil {
	// Handle invalid move or notation error
}
```

**UnsafeMoveText()** - High-performance notation parsing without move validation:

```go
game := chess.NewGame()
// Only use when you're certain the move is valid
_, err := game.UnsafeMoveText("e2e4", chess.UCI(), nil)
if err != nil {
	// Handle notation parsing error (should not occur with valid notation)
}
```

> **Performance Note**:
> - `UnsafeMove()` provides ~1.5x performance improvement over `Move()` by skipping validation
> - `UnsafeMoveText()` provides ~1.1x performance improvement over `MoveText()` by skipping move
    validation
> - Use unsafe variants only when moves are pre-validated or known to be legal

#### Valid Moves

Valid moves generated from the game's current position:

```go
game := chess.NewGame()
moves := game.LegalMoves()
game.Move(moves[0], nil)
fmt.Println(moves[0]) // b1a3
```

#### Parse Move Text

MoveText accepts move text using an explicit codec:

```go
game := chess.NewGame()
if _, err := game.MoveText("e4", chess.SAN(), nil); err != nil {
	// handle error
}
```

#### Move Validation

All move methods automatically validate moves according to chess rules. The `Move()` method validates moves before
execution and returns descriptive errors for invalid moves:

```go
game := chess.NewGame()

// A move from the list of legal moves always succeeds
legalMoves := game.LegalMoves()
if _, err := game.Move(legalMoves[0], nil); err != nil {
	fmt.Println("Move failed:", err)
}

// Move text is checked too; it is Black's turn
if _, err := game.MoveText("e5", chess.SAN(), nil); err != nil {
	fmt.Println("Move failed:", err)
}

// White has no pawn that can reach e5
_, err := game.MoveText("e5", chess.SAN(), nil)
fmt.Println(errors.Is(err, chess.ErrIllegalMove)) // true
```

For scenarios requiring maximum performance where moves are already validated:

```go
game := chess.NewGame()

// Option 1: Using Move structs directly (~1.5x faster)
legalMoves := game.LegalMoves()
selectedMove := legalMoves[0] // We know this is valid
if _, err := game.UnsafeMove(selectedMove, nil); err != nil {
	panic(err) // Should not happen with pre-validated moves
}

// Option 2: Using fully specified move text such as UCI (~1.1x faster).
// SAN needs the legal moves to be resolved, so UnsafeMoveText rejects it.
if _, err := game.UnsafeMoveText("e7e5", chess.UCI(), nil); err != nil {
	panic(err) // Should not happen with valid notation/moves
}
```

### Outcome

The outcome of the match is calculated automatically from the inputted moves if possible. Draw agreements, resignations,
and other human initiated outcomes can be inputted as well.

#### Checkmate

Black wins by checkmate (Fool's Mate):

```go
game := chess.NewGame()
game.MoveText("f3", chess.SAN(), nil)
game.MoveText("e6", chess.SAN(), nil)
game.MoveText("g4", chess.SAN(), nil)
game.MoveText("Qh4", chess.SAN(), nil)
fmt.Println(game.Outcome()) // 0-1
fmt.Println(game.Method()) // Checkmate
/*
 A B C D E F G H
8♜ ♞ ♝ - ♚ ♝ ♞ ♜
7♟ ♟ ♟ ♟ - ♟ ♟ ♟
6- - - - ♟ - - -
5- - - - - - - -
4- - - - - - ♙ ♛
3- - - - - ♙ - -
2♙ ♙ ♙ ♙ ♙ - - ♙
1♖ ♘ ♗ ♕ ♔ ♗ ♘ ♖
*/
``` 

#### Stalemate

Black king has no safe move:

```go
fenStr := "k1K5/8/8/8/8/8/8/1Q6 w - - 0 1"
fen, _ := chess.FEN(fenStr)
game := chess.NewGame(fen)
game.MoveText("Qb6", chess.SAN(), nil)
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // Stalemate
/*
 A B C D E F G H
8♚ - ♔ - - - - -
7- - - - - - - -
6- ♕ - - - - - -
5- - - - - - - -
4- - - - - - - -
3- - - - - - - -
2- - - - - - - -
1- - - - - - - -
*/
```

#### Resignation

Black resigns and white wins:

```go
game := chess.NewGame()
game.MoveText("f3", chess.SAN(), nil)
if err := game.Resign(chess.Black); err != nil {
	panic(err)
}
fmt.Println(game.Outcome()) // 1-0
fmt.Println(game.Method()) // Resignation
```

#### Draw Offer

Draw by mutual agreement:

```go
game := chess.NewGame()
game.Draw(chess.DrawOffer)
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // DrawOffer
```

#### Threefold Repetition

[Threefold repetition](https://en.wikipedia.org/wiki/Threefold_repetition) occurs when the position repeats three
times (not necessarily in a row). If this occurs both players have the option of taking a draw, but aren't required
until Fivefold Repetition.

```go
game := chess.NewGame()
moves := []string{"Nf3", "Nf6", "Ng1", "Ng8", "Nf3", "Nf6", "Ng1", "Ng8"}
for _, m := range moves {
game.MoveText(m, chess.SAN(), nil)
}
fmt.Println(game.EligibleDraws()) //  [DrawOffer ThreefoldRepetition]
```

#### Fivefold Repetition

According to the [FIDE Laws of Chess](http://www.fide.com/component/handbook/?id=171&view=article) if a position repeats
five times then the game is drawn automatically.

```go
game := chess.NewGame()
moves := []string{
"Nf3", "Nf6", "Ng1", "Ng8",
"Nf3", "Nf6", "Ng1", "Ng8",
"Nf3", "Nf6", "Ng1", "Ng8",
"Nf3", "Nf6", "Ng1", "Ng8",
}
for _, m := range moves {
game.MoveText(m, chess.SAN(), nil)
}
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // FivefoldRepetition
```

#### Fifty Move Rule

[Fifty-move rule](https://en.wikipedia.org/wiki/Fifty-move_rule) allows either player to claim a draw if no capture has
been made and no pawn has been moved in the last fifty moves.

```go
fen, _ := chess.FEN("2r3k1/1q1nbppp/r3p3/3pP3/pPpP4/P1Q2N2/2RN1PPP/2R4K b - b3 100 23")
game := chess.NewGame(fen)
game.Draw(chess.FiftyMoveRule)
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // FiftyMoveRule
```

#### Seventy Five Move Rule

According to [FIDE Laws of Chess Rule 9.6b](http://www.fide.com/component/handbook/?id=171&view=article) if 75
consecutive moves have been made without movement of any pawn or any capture, the game is drawn unless the last move was
checkmate.

```go
fen, _ := chess.FEN("2r3k1/1q1nbppp/r3p3/3pP3/pPpP4/P1Q2N2/2RN1PPP/2R4K b - b3 149 23")
game := chess.NewGame(fen)
game.MoveText("Kf8", chess.SAN(), nil)
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // SeventyFiveMoveRule
```  

#### Insufficient Material

[Impossibility of checkmate](https://en.wikipedia.org/wiki/Draw_%28chess%29#Draws_in_all_games), or insufficient
material, results when neither white or black has the pieces remaining to checkmate the opponent.

```go
fen, _ := chess.FEN("8/2k5/8/8/8/3K4/8/8 w - - 1 1")
game := chess.NewGame(fen)
fmt.Println(game.Outcome()) // 1/2-1/2
fmt.Println(game.Method()) // InsufficientMaterial
```

### PGN

[PGN](https://en.wikipedia.org/wiki/Portable_Game_Notation), or Portable Game Notation, is the most common serialization
format for chess matches. PGNs include move history and metadata about the match. Chess includes the ability to read and
write the PGN format.

#### Example PGN

```
[Event "F/S Return Match"]
[Site "Belgrade, Serbia JUG"]
[Date "1992.11.04"]
[Round "29"]
[White "Fischer, Robert J."]
[Black "Spassky, Boris V."]
[Result "1/2-1/2"]

1. e4 e5 2. Nf3 Nc6 3. Bb5 a6 {This opening is called the Ruy Lopez.}
4. Ba4 Nf6 5. O-O Be7 6. Re1 b5 7. Bb3 d6 8. c3 O-O 9. h3 Nb8 10. d4 Nbd7
11. c4 c6 12. cxb5 axb5 13. Nc3 Bb7 14. Bg5 b4 15. Nb1 h6 16. Bh4 c5 17. dxe5
Nxe4 18. Bxe7 Qxe7 19. exd6 Qf6 20. Nbd2 Nxd6 21. Nc4 Nxc4 22. Bxc4 Nb6
23. Ne5 Rae8 24. Bxf7+ Rxf7 25. Nxf7 Rxe1+ 26. Qxe1 Kxf7 27. Qe3 Qg5 28. Qxg5
hxg5 29. b3 Ke6 30. a3 Kd6 31. axb4 cxb4 32. Ra5 Nd5 33. f3 Bc8 34. Kf2 Bf5
35. Ra7 g6 36. Ra6+ Kc5 37. Ke1 Nf4 38. g3 Nxh3 39. Kd2 Kb5 40. Rd6 Kc5 41. Ra6
Nf2 42. g4 Bd3 43. Re6 1/2-1/2
```

#### Read PGN

Read one game with `ParsePGN`, or every game of a file with `PGNGames`:

```go
game, err := chess.ParsePGN(pgnReader)
if err != nil {
	// handle error
}

for game, err := range chess.PGNGames(pgnFile) {
	if err != nil {
		// handle error
	}
	fmt.Println(game.Tag("White"), "-", game.Tag("Black"))
}
```

#### Write PGN

Moves and tag pairs added to the PGN output:

```go
game := chess.NewGame()
game.SetTag("Event", "F/S Return Match")
game.MoveText("e4", chess.SAN(), nil)
game.MoveText("e5", chess.SAN(), nil)
fmt.Println(game)
/*
[Event "F/S Return Match"]

1.e4 e5  *
*/
```

#### PGN comment annotations

Parsed PGN comments preserve comment block boundaries, command annotation order, and duplicate command annotations. Use
`MoveNode.CommentBlocks()` when an importer needs structured access to each `{...}` block and the ordered text or command
items inside it. The returned blocks are defensive copies.

```go
game := chess.NewGame(pgn)
node := game.MoveTree().MainLine()[0]

for _, block := range node.CommentBlocks() {
	for _, item := range block.Items {
		switch item.Kind {
		case chess.CommentText:
			fmt.Println(item.Text)
		case chess.CommentCommand:
			fmt.Printf("%s=%s\n", item.Key, item.Value)
		}
	}
}
```

The helpers `MoveNode.Comments()`, `MoveNode.Command()`, `MoveNode.SetCommand()`, `MoveNode.SetComment()`, and
`MoveNode.AddComment()` remain available for callers that only need a flattened text comment or single command value.

#### Scan PGN

For parsing large PGN database files, use `PGNGames` (Go 1.23+ iterator):

```go
f, err := os.Open("lichess_db_standard_rated_2013-01.pgn")
if err != nil {
    panic(err)
}
defer f.Close()

for game, err := range chess.PGNGames(f) {
    if err != nil {
        log.Fatalf("Failed to parse game: %v", err)
    }
    fmt.Println(game.Tag("Site"))
    // Output: https://lichess.org/8jb5kiqw
}
```

Or use `PGNDecoder` directly for index/offset access:

```go
f, err := os.Open("lichess_db_standard_rated_2013-01.pgn")
if err != nil {
    panic(err)
}
defer f.Close()

dec := chess.NewPGNDecoder(f)
for {
    game, err := dec.Decode()
    if err == io.EOF {
        break
    }
    if err != nil {
        log.Fatalf("Failed to parse game: %v", err)
    }
    fmt.Println(game.Tag("Site"))
}
```

`PGNDecoder` fully decodes each record into a `Game`, including move tree
positions, SAN resolution, checks, castling, promotions, en passant, comments,
NAGs, and tag pairs. In v3.0.0-beta.2 this path was tuned for large PGN
imports: SAN moves are resolved from direct candidate origins, and internal
position snapshots avoid a separate heap-allocated board copy while public
defensive-copy APIs remain unchanged.

#### Scan PGN expanding all variations

To expand every variation into a distinct Game:

```go
f, err := os.Open("lichess_db_standard_rated_2013-01.pgn")
if err != nil {
    panic(err)
}
defer f.Close()

for game, err := range chess.PGNGames(f, chess.WithPGNExpandVariations()) {
    if err != nil {
        log.Fatalf("Failed to parse game: %v", err)
    }
    fmt.Println(game.Tag("Site"))
    // Output: https://lichess.org/8jb5kiqw
}
```

### FEN

[FEN](https://en.wikipedia.org/wiki/Forsyth–Edwards_Notation), or Forsyth–Edwards Notation, is the standard notation for
describing a board position. FENs include piece positions, turn, castle rights, en passant square, half move counter (
for [50 move rule](https://en.wikipedia.org/wiki/Fifty-move_rule)), and full move counter.

#### Read FEN

Parse a FEN into a `Position` with `ParseFEN`, or start a `Game` from one with
the `FEN` option:

```go
pos, err := chess.ParseFEN("rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1")
if err != nil {
	// handle error
}

opt, err := chess.FEN("rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1")
if err != nil {
	// handle error
}
game := chess.NewGame(opt)
```

#### Write FEN

`Position` writes three forms:

```go
pos.FEN()          // rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1 (as parsed; also String())
pos.CanonicalFEN() // rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq - 0 1  (en passant only if capturable)
pos.FENKey()       // rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3      (no clocks)
game.FEN()         // FEN of the game's current position
```

### Move Text Codecs

[Chess Notation](https://en.wikipedia.org/wiki/Chess_notation) define how moves are encoded in a serialized format.
Chess uses move text codecs when converting to and from PGN and for accepting move text.

#### Algebraic Notation

[Algebraic Notation](https://en.wikipedia.org/wiki/Algebraic_notation_(chess)) (or Standard Algebraic Notation) is the
official chess notation used by FIDE. Examples: e2, e5, O-O (short castling), e8=Q (promotion)

```go
game := chess.NewGame()
game.MoveText("e4", chess.SAN(), nil)
game.MoveText("e5", chess.SAN(), nil)
fmt.Println(game) // 1.e4 e5  *
```

#### Long Algebraic Notation

[Long Algebraic Notation](https://en.wikipedia.org/wiki/Algebraic_notation_(chess)#Long_algebraic_notation)
LongAlgebraic() is a more beginner friendly alternative to algebraic notation, where the origin of the piece is
visible as well as the destination. Examples: Rd1xd8+, Ng8f6.

```go
game := chess.NewGame()
game.MoveText("f2f3", chess.LongAlgebraic(), nil)
game.MoveText("e7e5", chess.LongAlgebraic(), nil)
game.MoveText("g2g4", chess.LongAlgebraic(), nil)
game.MoveText("Qd8h4", chess.LongAlgebraic(), nil)
fmt.Println(game) // 1.f2f3 e7e5 2.g2g4 Qd8h4#  0-1
```

#### UCI Notation

UCI notation is a more computer friendly alternative to algebraic notation. This notation is the Universal Chess
Interface notation. Examples: e2e4, e7e5, e1g1 (white short castling), e7e8q (for promotion)

```go
game := chess.NewGame()
game.MoveText("e2e4", chess.UCI(), nil)
game.MoveText("e7e5", chess.UCI(), nil)
fmt.Println(game) // 1.e4 e5  *
```

#### Text Representation

Board's Draw() method can be used to visualize a position using unicode chess symbols.

```go
game := chess.NewGame()
fmt.Println(game.Position().Board().Draw())
/*
 A B C D E F G H
8♜ ♞ ♝ ♛ ♚ ♝ ♞ ♜
7♟ ♟ ♟ ♟ ♟ ♟ ♟ ♟
6- - - - - - - -
5- - - - - - - -
4- - - - - - - -
3- - - - - - - -
2♙ ♙ ♙ ♙ ♙ ♙ ♙ ♙
1♖ ♘ ♗ ♕ ♔ ♗ ♘ ♖
*/
```

### Moves

`Game.Moves()` returns the main-line moves. For the moves with their
comments, NAGs and positions, walk the nodes of `MoveTree().MainLine()`.
Below is an example showing which side castled first.

```go
package main

import (
	"fmt"
	"os"

	"github.com/corentings/chess/v3"
)

func main() {
	f, err := os.Open("fixtures/pgns/0001.pgn")
	if err != nil {
		panic(err)
	}
	defer f.Close()
	game, err := chess.ParsePGN(f)
	if err != nil {
		panic(err)
	}
	for _, node := range game.MoveTree().MainLine() {
		m := node.Move()
		if m.HasTag(chess.KingSideCastle) || m.HasTag(chess.QueenSideCastle) {
			// The side that castled is the side to move before this node.
			fmt.Println(node.Parent().Position().Turn().Name(), "castled first")
			return
		}
	}
	fmt.Println("no side castled")
}
```

## Perft

[Perft](https://www.chessprogramming.org/Perft) (performance test) is the
standard correctness and performance benchmark for a chess move generator: it
counts every legal move sequence of a given length reachable from a starting
position. This package exposes Perft on `*Position`; the traversal uses the
same legality rules that govern normal play while applying moves through an
internal make/unmake path for performance.

### Bulk node count

```go
package main

import (
	"fmt"

	"github.com/corentings/chess/v3"
)

func main() {
	pos := chess.StartingPosition()
	fmt.Println("startpos d5:", pos.Perft(5)) // 4 865 609
	fmt.Println("startpos d6:", pos.Perft(6)) // 119 060 324
}
```

A depth of 0 returns 1 (the position itself counts as a leaf). A position with
no legal moves (checkmate or stalemate) returns 0 for any depth greater than 0.

### Per-move breakdown (`Divide`)

`Divide` returns the per-root-move Perft breakdown as a map from each legal
move to its leaf count. It is the standard way to localize a divergence when
two move generators disagree at a given depth.

```go
package main

import (
	"fmt"
	"sort"

	"github.com/corentings/chess/v3"
)

func main() {
	pos := chess.StartingPosition()
	results := pos.Divide(1)

	keys := make([]chess.Move, 0, len(results))
	for m := range results {
		keys = append(keys, m)
	}
	sort.Slice(keys, func(i, j int) bool {
		return keys[i].String() < keys[j].String()
	})
	for _, m := range keys {
		fmt.Printf("%s: %d\n", m, results[m])
	}
}
```

Map iteration order is unspecified; sort by `Move.String()` for a stable
display. Move strings are long-algebraic (`s1s2` plus a promotion suffix) and
are intended for debugging, not for chess notation.

### Canonical positions

The package's Perft tests verify six canonical positions from
[chessprogramming.org/Perft_Results](https://www.chessprogramming.org/Perft_Results)
through depth 4–6.

## Move Tree

A `Game` owns a `MoveTree` containing the moves that have been played. The root
is a synthetic position node before any move has been played. Each non-root
`MoveNode` holds the `Move` it represents, its `Position` after the move, its
parent and ordered continuations, plus comments, NAGs, and `[%clk ...]`-style
command annotations. The first continuation is the main line; later
continuations are variations.

Use `Game.Move`, `Game.UnsafeMove`, `Game.MoveText`, or
`Game.UnsafeMoveText` to play moves on the active cursor. Those methods keep
game legality, terminal outcome guards, and result evaluation in sync with the
tree. `MoveTree` exposes traversal, cursor navigation, and variation editing;
it does not expose a public API for advancing the active game state directly.

The v2 names `Game.PushMove`, `Game.PushNotationMove`, and
`Game.UnsafePushNotationMove` are gone; see [MIGRATION.md](MIGRATION.md).

```go
package main

import (
	"fmt"

	"github.com/corentings/chess/v3"
)

func main() {
	g := chess.NewGame()
	g.MoveText("e4", chess.SAN(), nil)
	g.MoveText("e5", chess.SAN(), nil)

	// Walk the main line.
	for _, n := range g.MoveTree().MainLine() {
		fmt.Printf("%s ", n.Move())
	}
	fmt.Println()
}
```

```go
package main

import (
	"fmt"
	"strings"

	"github.com/corentings/chess/v3"
)

func main() {
	g, _ := chess.ParsePGN(strings.NewReader(
		`[Result "*"] 1. e4 e5 (1... c5 {Sicilian}) 2. Nf3 *`,
	))

	tree := g.MoveTree()
	e4 := tree.Root().MainContinuation() // first move of the main line

	// Walk the main line by following the main continuation at each node.
	fmt.Print("main: ")
	for n := e4; n != nil; n = n.MainContinuation() {
		fmt.Printf("%s ", n.Move())
	}
	fmt.Println()

	// Enumerate sideline variations at e4.
	fmt.Print("variations at e4: ")
	for _, v := range e4.Variations() {
		fmt.Printf("%s ", v.Move())
	}
	fmt.Println()
}
```

Useful APIs over the tree:

- `Game.MoveTree() *MoveTree` — returns the game tree and active cursor.
- `MoveTree.Root() *MoveNode` — root position node.
- `MoveTree.Current() *MoveNode` — active cursor node.
- `MoveTree.MainLine() []*MoveNode` — main-line nodes, excluding the root.
- `MoveNode.MainContinuation() *MoveNode` — main-line continuation.
- `MoveNode.Continuations() []*MoveNode` — all continuations, main line
  first (`ContinuationsSeq()` iterates without allocating).
- `MoveNode.Variations() []*MoveNode` — sideline continuations.
- `MoveTree.AddVariation(parent *MoveNode, move Move) (*MoveNode, error)` —
  validate and append a sideline.
- `MoveTree.GoForward()`, `GoBack()`, `GoToContinuation(i)`, `GoTo(node)`,
  `GoToStart()`, `GoToEnd()` — move the cursor. The cursor *is* the game's
  current position: `Game.Position()`, `Game.LegalMoves()` and the move
  methods all act on it. Moves played away from the end of the main line add
  variations; the game's outcome belongs to the main line.
- `node.Move()`, `node.Position()`, `node.Comments()`, `node.NAGs()`,
  `node.Continuations()`, and `node.Parent()` — per-node data.

Perft does not store its results in the game tree; it walks a temporary move
tree internally, so it does not affect the `MoveTree` you see from `Game`.

## Performance

Chess has been performance tuned, using [pprof](https://golang.org/pkg/runtime/pprof/), with the goal of being fast
enough for use by chess bots. The original map based board representation was replaced
by [bitboards](https://chessprogramming.wikispaces.com/Bitboards) resulting in a large performance increase.

### Benchmarks

The benchmarks can be run with the following command:

```
go test -bench=.
```

Results vary by hardware. For comparative benchmarking use
[`benchstat`](https://pkg.go.dev/golang.org/x/perf/cmd/benchstat):

```
go test -bench=. -count=10 > new.txt
benchstat base.txt new.txt
```

See [CONTRIBUTING.md](./CONTRIBUTING.md) for the full benchmark workflow.

The v3.0.0-beta.2 PGN decode work was measured with:

```
go test -run '^$' -bench '^BenchmarkPGN_FullGameDecode_(BigBig|Big|CompleteGameDetails|ExpandVariations)$' -benchmem -count=6 ./
```

On the project `big_big.pgn` fixture, `BenchmarkPGN_FullGameDecode_BigBig`
improved from roughly `1.48s/op` and `6.62M allocs/op` to roughly `0.91s/op`
and `5.55M allocs/op` on the maintainer benchmark machine.
