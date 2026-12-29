// SAN resolver: parses and resolves Standard Algebraic Notation move text.
//
// Codec-internal companion to notation.go. The MoveTextCodec (see
// move_text_codec.go, ADR-013) is the public surface; this file holds the SAN
// parse and resolution used by the SAN and PGN-import notation types.

package chess

import (
	"fmt"
	"strings"
)

type sanMoveData struct {
	castle     string
	piece      PieceType
	originFile string
	originRank string
	dest       Square
	capture    bool
	promotion  PieceType
	canonical  bool
}

func resolveSANMove(pos *Position, data sanMoveData) (Move, error) {
	if data.castle != "" {
		return resolveSANCastle(pos, data.castle)
	}
	if data.dest == NoSquare {
		return Move{}, errorsInvalidSANMove()
	}

	if matched, ok := resolveSANMoveDirect(pos, data); ok {
		return matched, nil
	}

	var mismatchReasons []string
	originFile, originRank := sanOriginHints(data)

	var matched Move
	matchedMove := false
	visitLegalMoves(pos, generateLegalAnnotated, func(m Move) bool {
		if m.To() != data.dest {
			return false
		}
		if reason := sanMismatchReason(pos, data, m, originFile, originRank); reason != "" {
			mismatchReasons = append(mismatchReasons, reason)
			return false
		}

		matched = m
		matchedMove = true
		return true
	})

	if matchedMove {
		return matched, nil
	}
	if len(mismatchReasons) > 0 {
		return Move{}, fmt.Errorf("%w: no legal move matches: %s", ErrIllegalMove, strings.Join(mismatchReasons, "; "))
	}
	return Move{}, errorsInvalidSANMove()
}

// sanOriginHints returns the origin file letter and zero-based origin rank from
// the disambiguation in data, or 0 and -1 for the parts that are absent.
func sanOriginHints(data sanMoveData) (byte, int8) {
	originFile := byte(0)
	if data.originFile != "" {
		originFile = data.originFile[0]
	}
	originRank := int8(-1)
	if data.originRank != "" {
		originRank = int8(data.originRank[0] - '1')
	}
	return originFile, originRank
}

// sanMismatchReason explains why the legal move m to data.dest does not match
// data, or returns "" when it does.
func sanMismatchReason(pos *Position, data sanMoveData, m Move, originFile byte, originRank int8) string {
	piece := pos.board.Piece(m.From())
	if piece.Type() != data.piece {
		return "piece type mismatch"
	}
	if originFile != 0 && m.From().File().Byte() != originFile {
		return "origin file mismatch"
	}
	if originRank >= 0 && int8(m.From().Rank()) != originRank {
		return fmt.Sprintf("origin rank mismatch: %d", m.From()/8+1)
	}
	if data.canonical && data.piece != Pawn && data.originFile+data.originRank != formS1(pos, m) {
		return "disambiguation mismatch"
	}

	moveCaptures := m.HasTag(Capture) || m.HasTag(EnPassant)
	if data.capture != moveCaptures {
		return "capture mismatch"
	}
	if data.promotion != NoPieceType && m.promo != data.promotion {
		return "promotion mismatch"
	}
	return ""
}

//nolint:gocognit // Runs on every SAN decode: extracting the per-candidate checks costs about 1%.
func resolveSANMoveDirect(pos *Position, data sanMoveData) (Move, bool) {
	var origins [16]Square
	count := sanCandidateOrigins(pos, data, &origins)
	if count == 0 {
		return Move{}, false
	}

	originFile := byte(0)
	if data.originFile != "" {
		originFile = data.originFile[0]
	}
	originRank := int8(-1)
	if data.originRank != "" {
		originRank = int8(data.originRank[0] - '1')
	}

	for i := range count {
		s1 := origins[i]
		if originFile != 0 && s1.File().Byte() != originFile {
			continue
		}
		if originRank >= 0 && int8(s1.Rank()) != originRank {
			continue
		}

		p := pos.board.Piece(s1)
		if p.Type() != data.piece || p.Color() != pos.turn {
			continue
		}

		m := Move{s1: s1, s2: data.dest, promo: data.promotion}
		if data.piece == Pawn && data.promotion == NoPieceType && pawnPromotes(pos.turn, data.dest) {
			continue
		}
		if data.piece != Pawn && data.promotion != NoPieceType {
			continue
		}

		tags, ok := newLegality(pos, generateLegalAnnotated).legal(m)
		if !ok {
			continue
		}
		m.tags = tags

		moveCaptures := m.HasTag(Capture) || m.HasTag(EnPassant)
		if data.capture != moveCaptures {
			continue
		}
		if data.canonical && data.piece != Pawn && data.originFile+data.originRank != formS1(pos, m) {
			continue
		}

		return m, true
	}
	return Move{}, false
}

func sanCandidateOrigins(pos *Position, data sanMoveData, origins *[16]Square) int {
	switch data.piece {
	case Pawn:
		return sanPawnCandidateOrigins(pos, data, origins)
	case Knight:
		return sanOriginsFromBitboard(pos.board.bbForPiece(NewPiece(Knight, pos.turn))&bbKnightMoves[data.dest], origins)
	case Bishop:
		occ := ^pos.board.emptySqs
		return sanOriginsFromBitboard(pos.board.bbForPiece(NewPiece(Bishop, pos.turn))&diaAttack(occ, data.dest), origins)
	case Rook:
		occ := ^pos.board.emptySqs
		return sanOriginsFromBitboard(pos.board.bbForPiece(NewPiece(Rook, pos.turn))&hvAttack(occ, data.dest), origins)
	case Queen:
		occ := ^pos.board.emptySqs
		return sanOriginsFromBitboard(pos.board.bbForPiece(NewPiece(Queen, pos.turn))&(diaAttack(occ, data.dest)|hvAttack(occ, data.dest)), origins)
	case King:
		return sanOriginsFromBitboard(pos.board.bbForPiece(NewPiece(King, pos.turn))&bbKingMoves[data.dest], origins)
	default:
		return 0
	}
}

func sanOriginsFromBitboard(bb bitboard, origins *[16]Square) int {
	count := 0
	for bits := bb; bits != 0; bits &= bits - 1 {
		origins[count] = squareFromBit(bits & -bits)
		count++
	}
	return count
}

func sanPawnCandidateOrigins(pos *Position, data sanMoveData, origins *[16]Square) int {
	pawns := pos.board.bbForPiece(NewPiece(Pawn, pos.turn))
	if data.capture {
		return sanPawnCaptureOrigins(pos.turn, data.dest, pawns, origins)
	}
	return sanPawnPushOrigins(pos, data.dest, pawns, origins)
}

// sanPawnCaptureOrigins fills origins with the pawns of turn that can capture
// on dest, the one nearer the a-file first.
func sanPawnCaptureOrigins(turn Color, dest Square, pawns bitboard, origins *[16]Square) int {
	aSide, hSide := dest-9, dest-7
	if turn != White {
		aSide, hSide = dest+7, dest+9
	}
	count := 0
	if dest.File() != FileA {
		count = addSANPawnOrigin(origins, count, pawns, aSide)
	}
	if dest.File() != FileH {
		count = addSANPawnOrigin(origins, count, pawns, hSide)
	}
	return count
}

// sanPawnPushOrigins fills origins with the pawns of the side to move that can
// advance to dest, by one square or by two.
func sanPawnPushOrigins(pos *Position, dest Square, pawns bitboard, origins *[16]Square) int {
	one, two, doubleRank := dest-8, dest-16, Rank4
	reachable := dest.Rank() > Rank1
	if pos.turn != White {
		one, two, doubleRank = dest+8, dest+16, Rank5
		reachable = dest.Rank() < Rank8
	}
	if !reachable {
		return 0
	}
	count := addSANPawnOrigin(origins, 0, pawns, one)
	if dest.Rank() == doubleRank && !pos.board.isOccupied(one) {
		count = addSANPawnOrigin(origins, count, pawns, two)
	}
	return count
}

// addSANPawnOrigin appends sq to origins when it holds one of pawns, and returns
// the new number of origins.
func addSANPawnOrigin(origins *[16]Square, count int, pawns bitboard, sq Square) int {
	if sq < A1 || sq > H8 || pawns&bbForSquare(sq) == 0 {
		return count
	}
	origins[count] = sq
	return count + 1
}

func pawnPromotes(turn Color, dest Square) bool {
	return (turn == White && dest.Rank() == Rank8) || (turn == Black && dest.Rank() == Rank1)
}

func resolveSANCastle(pos *Position, castle string) (Move, error) {
	var castles [2]Move
	count := castleMovesInto(pos, &castles, generateLegalAnnotated)
	for _, m := range castles[:count] {
		if castle == castleKS && m.HasTag(KingSideCastle) {
			return m, nil
		}
		if castle == castleQS && m.HasTag(QueenSideCastle) {
			return m, nil
		}
	}
	return Move{}, errorsInvalidSANMove()
}

func errorsInvalidSANMove() error {
	return fmt.Errorf("%w: no legal move matches", ErrIllegalMove)
}

func squareFromFileRank(file, rank byte) Square {
	if file < 'a' || file > 'h' || rank < '1' || rank > '8' {
		return NoSquare
	}
	return Square((file - 'a') + (rank-'1')*8)
}
