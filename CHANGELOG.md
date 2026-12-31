# Changelog
All notable changes to this project will be documented in this file. See [conventional commits](https://www.conventionalcommits.org/) for commit guidelines.

## Unreleased

- - -
## v3.0.0-beta.7 - 2026-12-31

#### Breaking Changes
- rename `image.SVGOptions` to `image.Options`, since `image.GIF()` takes it too.

#### Dependencies
- update `rasterx`.

- - -
## v3.0.0-beta.6 - 2026-12-31

#### Features
- add `image.GIF()`, which writes an animated GIF from a list of positions. It
  takes the same `SVGOptions` as `image.SVG()`. The `image` package now depends
  on `oksvg`, `rasterx` and `golang.org/x/image`.

#### Dependencies
- the module now requires Go 1.26.

#### Performance
- `PGNEvents` makes about half as many allocations.

#### Documentation
- fix the examples of the README files, and complete MIGRATION.md.

#### Fixes
- fix the invalid fill color of the black queen and rook SVGs.
- `LongAlgebraic` decoding accepts the full origin square of piece moves, such
  as `Ng1f3`; it rejected most of the moves that it encodes itself.
- `NoSquare.String()` returns `-` instead of panicking.
- PGN decoding: a reader that fails mid-stream now returns its error instead
  of looping forever; `PGNDecoder.Decode`, `PGNGames` and `PGNRecords`
  surface the read failure to the caller.
- PGN decoding: a tagless game preceded by a `;` comment containing a `1` is
  no longer silently dropped, and input whose buffered data ends on that `1`
  no longer panics.

- - -
## v3.0.0-beta.5 - 2026-10-18

#### Breaking Changes
- remove the deprecated `Game.PushMove`, `Game.PushMoveText`, and
  `Game.UnsafePushMoveText` wrappers; use `Game.MoveText` /
  `Game.UnsafeMoveText`.
- remove the deprecated `ColorFromString`, `SquareFromString`,
  `PieceTypeFromString`, and `PieceTypeFromByte`; use the `Parse*` helpers.
- remove `GetPolyglotHashes`, which leaked a mutable slice over the package's
  static Polyglot table.
- unexport the PGN `Parser` type; it had no public constructor.
- move `uci.FakeAdapter` out of the public API into the package tests.
- use "legal" for every move list: `ValidMoves` becomes `LegalMoves` on
  `Game` and `Position`, and `Position.ValidMovesIter` becomes
  `Position.LegalMovesSeq() iter.Seq[Move]`. `Position.ValidMovesUnsafe` is
  now internal.
- replace `Position.UnsafeMoves` (only the illegal subset) with
  `Position.PseudoLegalMoves`; remove `Game.UnsafeMoves`.
- make the PGN lexer internal: `Lexer`, `NewLexer`, `Token`, `TokenType` and
  its 33 constants (`EOF`, `SQUARE`, `CHECKMATE`, `NullMove`, ...) are no
  longer exported. `ParserError` keeps `Message`, `TokenValue` and
  `Position`; its `TokenType` field is now unexported.
- move Polyglot opening books to the new `polyglot` package: `polyglot.Book`,
  `Load`, `LoadBytes`, `NewBook`, `Entry`, `RawMove`, `WeightedMove`,
  `EncodeMove`, `DecodeMove`; `ChessMoves` becomes `Moves` and `ToMoveMap`
  becomes `WeightedMoves`. `PieceType.ToPolyglotPromotionValue` is removed.
- rename tag accessors to `Game.Tag`, `Game.SetTag` (no return value) and
  `Game.RemoveTag`; unexport `TagPairs`. Rename `MoveNode.GetCommand` to
  `MoveNode.Command`.
- rename the FEN accessors: `Position.FEN()` is the FEN (`String()` still
  returns it), `XFENString` becomes `CanonicalFEN`, `PositionKey` becomes
  `FENKey`.
- return `Bitboard` from `Board.AttacksFrom` and `Position.Checkers`.
- iterators return `iter.Seq`: `Bitboard.Squares()`, `MoveNode.ContinuationsSeq()`
  (was `ChildrenIter`), `Position.LegalMovesSeq()`.
- replace `Board.Draw2(perspective, darkMode)` with
  `Board.DrawWith(DrawOptions)`.
- add the `GameOption` and `uci.EngineOption` types; `uci.Debug` becomes the
  constructor `uci.Debug()`.
- rename `uci.Engine.Getpid` to `Pid`.
- `Game.NullMove` takes `*MoveInsertOptions` like the other move methods.
- remove `MoveNode.Number`, an undocumented alias of `FullMoveNumber`.
- make `PGNRenderer` and `DefaultPGNRenderer` internal; use `Game.String` and
  `Game.WritePGN`.
- rename `Position.Status` to `Position.Method` and `Setup.FullMoveNo` to
  `Setup.FullMoveNumber`.
- `NewBoard`, `Board.Flip`, `Board.Rotate` and `Board.Transpose` no longer
  return an error; they could not fail.
- remove `Game.MoveList`, `MoveList` and `MoveListEntry`; use `Game.Moves` or
  the nodes of `MoveTree().MainLine()`.
- in `polyglot`, `RawMove.ToMove` is `ChessMove` and `FindMoves` is `Entries`.
- rename `Move.S1`, `S2` and `Promo` to `From`, `To` and `Promotion`, like
  `RawMoveText`.
- replace `Game.SetOutcomeMethod(OutcomeMethodPair)` with
  `Game.SetOutcome(outcome, method)`; remove `OutcomeMethodPair`.
- remove `ValidateSAN`; use `SAN().ValidateSyntax`.
- rename `DecodePGNGamesParallel` to `PGNGamesParallel`.
- move `MainChild` and `Variations` from `MoveTree` (taking a node) to
  `MoveNode`, named `MoveNode.MainContinuation` and `MoveNode.Variations`;
  `MoveTree.Continuations(n)` becomes `MoveNode.Continuations()` and
  `MoveNode.Children` is renamed to match.
- `MoveNode.SetComment` replaces the comment text but keeps commands such as
  `[%clk]`; it used to delete them.
- remove `PieceType.Bytes`; `PieceType.String` gives the same letter.
- name the `MoveTree` cursor moves consistently: `Forward(i)` becomes
  `GoToContinuation(i)`, `Goto` becomes `GoTo`, `Reset` becomes `GoToStart`;
  `NavigateToMainLine` is removed and `GoToEnd` is added.
- `uci.Cmd` is reduced to `String` and `IsDone`, so any such type can be
  run (e.g. a raw `debug on`); `Handle` and `LockRequired` are internal.
- remove `HashFromFEN`; use `ParseFEN(fen)` and `ZobristHash()`, which also
  validates the position.
- make the lexer diagnostics internal: `PGNError` and the
  `ErrUnterminatedComment`, `ErrUnterminatedQuote`, `ErrInvalidCommand`,
  `ErrInvalidPiece`, `ErrInvalidSquare`, `ErrInvalidRank` constructors never
  reached callers.
- `Position.Ply()` now counts half-moves played (0 at the start, 1 after
  1.e4), matching `MoveNode.Ply()`; it used to be one higher.

#### Performance
- `NewBoard` reads its map once instead of once per piece kind, making
  `ParseFEN` about 6x faster (15 µs to 2.6 µs on the starting position).

#### Fixes
- a finished game accepts moves played from an earlier node: they become
  variations and keep the game's outcome, which belongs to the main line.
  Only extending the main line of a finished game returns
  `ErrGameAlreadyEnded`; promoting a line re-evaluates the outcome.
- PGN framing: a game without tags is no longer dropped when it precedes a
  tagged game or contains a `[%...]` command, consecutive games without tags
  are split, and a leading UTF-8 byte order mark is skipped.
- `Position.Update`, `ApplyInPlace` and `Game.UnsafeMove` infer the en passant
  and standard castling tags of a move built with `NewMove`; before, the rook
  or the captured pawn was left in place.
- every illegal-move error wraps `ErrIllegalMove`, including SAN and UCI move
  text and PGN decoding; `ParserError` gains `Unwrap` so `errors.Is` reaches
  the cause.
- PGN header errors no longer repeat the "invalid PGN" prefix, and
  `PGNRecord.Decode` errors now wrap `ErrInvalidPGN` like the other decoders.

#### Features
- add the `TimeForfeit`, `Abandoned`, `Adjudication` and `RulesInfraction`
  methods; PGN decoding sets them from the `Termination` tag.
- add `Game.Tags()`, which returns a copy of all PGN tags.
- add `ParseFEN`, which returns a validated `*Position`.
- add `Position.PseudoLegalMoves()`.
- add `Position.FullMoveNumber()`, the FEN full-move field.
- add `Position.Setup()`, the inverse of `NewPosition`.
- add `MoveNode.RemoveCommand` and `MoveNode.SetCommentBlocks`.
- `ApplyInPlace` is now covered by equivalence tests against `Update`.

## v2.7.1 - 2026-12-31
#### Bug Fixes
- return `-` from `NoSquare.String()` instead of panicking.

- - -
## v2.7.0 - 2026-12-28
#### Features
- add `image.GIF()` to write animated GIFs from a sequence of boards (#131).
- add `WithScannerBufferSize()` to scan games larger than the default 64 KiB token limit (#133).
- add `Scanner.LastError()` to report read errors that end a scan (#129).
#### Bug Fixes
- scan every game of a PGN file whose games have no tags (#134).
- stop dropping a game without tags when a comment containing a digit precedes it, and fix a panic when the buffered input ends with `1` (#147).
- fix the invalid fill color of the black queen and rook SVGs (#131).
#### Documentation
- add contributing guidelines (#149) and a README banner (#142).
#### Dependencies
- the module now requires Go 1.26 and adds `oksvg`, `rasterx` and `golang.org/x/image` for GIF output.

- - -
## v2.6.1 - 2026-10-17
#### Bug Fixes
- stop writing alternatives to a variation's next move twice in PGN output, which produced PGN that could not be re-parsed (#104).

- - -
## v2.6.0 - 2026-08-17
#### Features
- add `Board.AttacksFrom()` for piece attack-map queries (#126).

- - -
## v3.0.0-beta.4 - 2026-07-24

#### Features
- add first-class Chess960 (Fischer Random) support: `Variant`,
  `Chess960Setup(index)`, all 960 indexed starts, variant-aware legal
  castling, Shredder-FEN output with Shredder/X-FEN input, Chess960 PGN
  Variant/SetUp/FEN round-trips, and binary variant persistence (ADR-022).
- add Chess960 UCI support: `uciNotation` encodes castling in the
  king-to-rook form (e.g. `e1h1`) and decodes both king-to-rook and
  king-to-destination forms; the `uci` engine client negotiates
  `UCI_Chess960` when the engine advertises it (ADR-023).
- add `EmptySetup`, `InitialSetup`, `Setup.SwapTurn`, and `Setup.Mirror` for
  explicit position construction and analysis.
- relax FEN import: accept one to six fields, whitespace separators, and
  fullmove number zero while preserving canonical output.

#### Fixes
- add `ErrInvalidFEN` and `ErrInvalidPGN`; FEN/PGN parsing now wraps typed
  sentinel errors so callers can use `errors.Is`.
- correct the v3 hash migration documentation: removed hash APIs have no
  deprecated compatibility path.
- - -
## v3.0.0-beta.3 - 2026-07-20

#### Breaking Changes
- remove `Position.ChangeTurn()` (dead: no internal callers; turn mutation is not a public operation).
- remove `Game.Comments()` and the unexported `Game.comments` field; move annotations live on `MoveNode` (amends ADR-011).
- remove `GameScanned` and `TokenizeGame`; production PGN decode is lazy via `ParsePGN` / `PGNRecords` (and `parser.Parse` internally), driven by `lexerTokenSource`. The parser's `[]Token` test seam (`newParser`, `sliceTokenSource`, exported via `export_test.go:NewParser`) remains for state-machine unit tests (amends ADR-015).
- remove `PositionCursor`; promote its methods onto `MoveTree` as `Peek`, `Forward(idx)`, `Goto(node)`, `Reset`. Remove `Game.Cursor()` and `MoveTree.Cursor()`. Position snapshots continue via `MoveNode.Position()` / `Game.Position()`; `MoveTree.Peek()` is a zero-copy alias. `Goto` rejects nodes from a different tree.

#### Removed
- remove dead internal helper `sortedCommandKeys` (pgn_renderer.go).

#### Changed
- `Game.copy()` no longer aliases the move tree; every caller (`Clone`, `UnmarshalText`, `Split`, the test `PGN` option) sets the tree explicitly. Removes a latent shared-tree footgun without changing observable behaviour.
- consolidate PGN parse locality: `parsePGNText` and `lexerTokenSource` move from `framer.go` to `pgn.go`, next to the `Parser` they feed; `framer.go` is now honestly framing + the tokenize bridge.
- relabel the move-text notation layer as codec internals: header comments on `notation.go` and `notation_resolver.go` (renamed from `san_resolver.go`); no behaviour change (ADR-013, ADR-016).
- fix a cursor leak in PGN variation parsing on err returns: `parseVariation` (pgn.go) now uses `defer` to restore the active cursor so any err path inside a variation no longer strands the cursor inside the abandoned subtree (amends ADR-018).
- `opening`: `DefaultBook()` initializes the default book lazily via `sync.Once` on first call, honoring ADR-005. Importing the package no longer parses the embedded ECO table or risks a panic at load time; the first call pays the one-time parse cost.

- - -

## v3.0.0-beta.2 - 2026-06-29

#### Performance
- speed up full PGN-to-`Game` decoding by resolving SAN moves from direct candidate origins instead of scanning every legal move.
- reduce parsed position snapshot allocation count by storing board state directly inside internal `Position` values while keeping public defensive-copy APIs unchanged.
- keep full PGN decode behavior compatible for move tags, checks, castling, promotions, en passant, variations, and parser errors.

#### Documentation
- document the v3 beta PGN decode performance profile and benchmark workflow.

- - -

## v3.0.0-beta.1 - 2026-06-19

v3 is a major redesign implementing RFC-001.
See [MIGRATION.md](MIGRATION.md) for a detailed guide to upgrading from v2.

#### Breaking Changes
- module path changed to `github.com/corentings/chess/v3`.
- `Move` is now a 4-field value type (`s1`, `s2`, `promo`, `tags`), passed by value everywhere — `Move()` and `UnsafeMove()` accept `Move` not `*Move`.
- UCI command globals replaced with struct literals: `CmdUCI{}`, `CmdIsReady{}`, `CmdUCINewGame{}`, etc.
- `Game.Resign(color)` now returns `error`.
- `Game.Outcome` and `Game.Method` merged into `Outcome` + `OutcomeMethodPair` with `SetOutcomeMethod`/`ClearOutcome`.
- `Opening.Game()` returns a caller-owned clone of a pre-computed game.
- `Position.Hash()` (MD5) removed; use `Position.ZobristHash()` (uint64). `ZobristHasher`/`NewChessHasher`/`NewZobristHasher`/`ZobristHashToUint64`/`GetPolyglotHashBytes` also removed; see MIGRATION.md.
- `opening.Opening` renamed to `opening.Entry` (stuttered at call site).
- `(*PolyglotBook).GetRandomMove` → `RandomMove`; `GetChessMoves` → `ChessMoves` (no `Get` prefix on non-trivial operations).

#### Features
- move tree with full variation support (`Variations`, `AddVariation`, `Split`).
- extracted PGN renderer (`PGNRenderer`, `DefaultPGNRenderer`, `RenderGameTo`).
- `Game.WritePGN(w)` for direct writer output.
- UCI Adapter pattern (`Adapter`, `SubprocessAdapter`, `FakeAdapter`) for testability.
- SVG image generation API: `SVG(w, *Position, *SVGOptions)` with `//go:embed` piece assets.
- opening book: `NewBook(io.Reader)` for custom data, `DefaultBook()` singleton.
- notation `Encode`/`Decode` with value semantics.

#### Performance
- incremental Zobrist hashing with `Position.ZobristHash()`.
- mailbox `[64]Piece` for O(1) `Board.Piece()` lookups.
- zero-allocation `BookECO.Find` via compact `uint32` move keys.
- non-allocating `Position.SamePosition` fallback (direct struct comparison).
- `Position.ValidMovesUnsafe()` and `Position.ValidMovesIter()` for allocation-sensitive callers.

## v2.5.1 - 2026-06-19
#### Features
- preserve PGN annotation block structure and add `Move.CommentBlocks()` for ordered comment items.
#### Performance
- cache board mailbox lookups for O(1) `Piece()` access.
- eliminate heap allocations in move tag generation.
- reduce PGN parser position copies.
- add `Position.ValidMovesUnsafe()` and `Position.ValidMovesIter()` for allocation-sensitive callers.
- cache Zobrist hashes for fast current position comparison and repetition detection.
#### Refactoring
- standardize error handling and remove dead code.
- replace image module go-bindata assets with `//go:embed`.
- add opening book singleton and concurrency safety.
#### Tests
- add Game current position invariant coverage.

- - -
## v2.3.2 - 2025-10-08

- - -

## v2.3.1 - 2025-09-25
#### Bug Fixes
- pgn disambiguation squares (#75) - (362a897) - Corentin Giaufer Saubert
- Potential fix for code scanning alert no. 1: Workflow does not contain permissions (#74) - (34f57bc) - Corentin Giaufer Saubert
#### Documentation
- improve formatting and readability in README.md - (f9102d2) - CorentinGS
#### Refactoring
- clean up code by removing unnecessary blank lines and optimizing variable initialization - (eefa43f) - CorentinGS
- reorganize fields in Scanner and SearchResults structs for clarity - (6a3f038) - CorentinGS
- streamline variable initialization in parseMoveText function - (a508986) - CorentinGS
- improve error handling in TestBytesBookSource and enhance string comparison in TestChessHasher - (503a6d7) - CorentinGS
- optimize token handling in parseMoveText - (71f7da8) - CorentinGS
- simplify cloneChildren method by removing unnecessary nil check - (5f4e014) - CorentinGS
- simplify evaluatePositionStatus method and optimize path collection in Split - (9879d58) - CorentinGS
- remove unnecessary break statements in addTags function - (712f228) - CorentinGS

- - -

## v2.3.0 - 2025-09-18
#### Bug Fixes
- experiment for issue #61 - (5231e8f) - CorentinGS
#### Documentation
- update README examples to use PushNotationMove for consistency - (cd1dbc6) - CorentinGS
- update README with move validation enhancements and UnsafeMove method details - (63bdd33) - CorentinGS
#### Features
- enhance move validation and add UnsafePushNotationMove for performance - (dd84264) - CorentinGS
- add UnsafeMove method for high-performance move handling and related tests - (550a75b) - CorentinGS

- - -

## v2.2.0 - 2025-08-06
#### Features
- add ValidateSAN function and comprehensive tests - (30701c7) - CorentinGS
- Add support for root move comments in PGN output (#68) - (3f55e9c) - Corentin Giaufer Saubert

- - -

## v2.1.0 - 2025-07-13
#### Bug Fixes
- fatal formatting - (32ce606) - Corentin Giaufer Saubert
#### Refactoring
- rename example functions for clarity in opening tests - (87b468c) - CorentinGS

- - -

## v2.0.10 - 2025-07-07
#### Bug Fixes
- ambiguous moves in PGN; Add PGN test case (#47) - (0a2700b) - TheNipanen

- - -

## v2.0.9 - 2025-06-16
#### Bug Fixes
- PGN parser (#45) - (2246d84) - Corentin Giaufer Saubert

- - -

## v2.0.8 - 2025-05-13

- - -

## v2.0.7 - 2025-04-16
#### Bug Fixes
- handle castle tags correctly (#35) - (75912a7) - Tiago Gottardo
#### Features
- support multiple move notations via PushNotationMove (#33) - (4ae9552) - Tiago Gottardo

- - -

## v2.0.6 - 2025-03-31
#### Features
- enhance UCI move handling with position context and add tests (#30) - (ce3144c) - Corentin Giaufer Saubert

- - -

## v2.0.5 - 2025-02-13
#### Features
- enhance position handling in notation decoding (#27) - (e21d500) - Corentin Giaufer Saubert
- add SetComment method and related tests for Move struct (#28) - (7b215f0) - Corentin Giaufer Saubert

- - -

## v2.0.4 - 2025-02-05
#### Features
- improve perf and uci notation (#26) - (85f540d) - Corentin Giaufer Saubert

- - -

## v2.0.3 - 2025-02-04
#### Bug Fixes
- game.String() respects the defined order (#23) - (17ab924) - Sönke Werner Köster
#### Features
- update move number handling to use int type and improve parsing logic (#25) - (7e9b22e) - Corentin Giaufer Saubert
- implement UCI conversion for castling moves in polyglot - (ebe4434) - CorentinGS

- - -

## v2.0.2 - 2025-02-02
#### Bug Fixes
- output pgn for game string representation (#19) - (776f4ec) - Corentin Giaufer Saubert
- 🐛 add support for multiple commands in moves and update dependencies (#16) - (6e2ec58) - Corentin Giaufer Saubert
- better handling of map - (3ed4f1c) - CorentinGS
#### Features
- add tag prefix configuration for version handling - (dbf2007) - CorentinGS
- add GetRootMove method to retrieve the root move of the game - (81d9023) - CorentinGS
- add cog for version handling - (8659047) - CorentinGS

- - -

## 2.0.1 - 2025-01-23
#### Bug Fixes
- **(golanci-lint)** 🚨 try to fix some linters warnings (#2) - (44962f6) - Corentin Giaufer Saubert
- Handle ignored errors in fmt.Sscanf and fmt.Fprintf calls - (651d1d5) - CorentinGS
- parsing commands and variations - (397e104) - Corentin Giaufer Saubert
- golang version - (5c88ba1) - CorentinGS
- forgot reference - (7cf9b3e) - CorentinGS
- linter warnings - (8fa67cf) - CorentinGS
- notation convention - (cc7669c) - CorentinGS
- improve Move allocation and reduce heap allocations - (c9d58c0) - CorentinGS
- remove map allocation from the loop - (a48f2fd) - CorentinGS
- reduce allocations - (98fe8e2) - CorentinGS
- remove string usage which lead to a lot of allocation and replace with much more efficient code - (5b4e482) - CorentinGS
#### Continuous Integration
- 👷 add ci - (f25315f) - CorentinGS
#### Features
- add getters and setters for the move struct - (e811cd5) - CorentinGS
- improve godoc and simplify code (#14) - (cb10e7d) - Corentin Giaufer Saubert
- add codecov token - (ff62fc4) - CorentinGS
- work on the parser - (6246236) - CorentinGS
- use a byte buffer in board.String to improve performances - (4159504) - CorentinGS
- ChangeTurn function - (286b62a) - CorentinGS
- Expose getPiece as GetPiece - (f1cb08b) - Barak Michener
#### Miscellaneous Chores
- update packages - (b5d0abf) - CorentinGS
#### Performance Improvements
- **(allocs)** ⚡ reduce allocations by using string builder and replacing strings by bytes when possible. - (4f11f5c) - Corentin Giaufer Saubert
#### Refactoring
- `MoveStr` and integrate `PushMove` functionality. (#3) - (4c75fb7) - Corentin Giaufer Saubert
- declare my own module as I'm not going to make PR on the upstream but keep it as an active fork for my own - (3f44c4e) - CorentinGS

- - -

Changelog generated by [cocogitto](https://github.com/cocogitto/cocogitto).
