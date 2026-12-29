package uci

import (
	"errors"
	"fmt"
	"strconv"
	"strings"
	"time"

	"github.com/corentings/chess/v3"
)

var errMissingWdl = errors.New("uci: wdl unavailable; this is mostly likely because UCI_ShowWDL has not been set")

// SearchResults is the result from the most recent CmdGo invocation.  It includes
// data such as the following:
// info depth 21 seldepth 31 multipv 1 score cp 39 nodes 862438 nps 860716 hashfull 409 tbhits 0 time 1002 pv e2e4
// bestmove e2e4 ponder c7c5.
type SearchResults struct {
	BestMove    chess.Move
	Ponder      chess.Move
	MultiPVInfo []Info
	Info        Info
}

func (r SearchResults) copy() SearchResults {
	return SearchResults{
		BestMove:    r.BestMove,
		Ponder:      r.Ponder,
		MultiPVInfo: copyInfoSlice(r.MultiPVInfo),
		Info:        r.Info.copy(),
	}
}

// Info corresponds to the "info" engine output:
// the engine wants to send infos to the GUI. This should be done whenever one of the info has changed.
// The engine can send only selected infos and multiple infos can be send with one info command,
// e.g. "info currmove e2e4 currmovenumber 1" or
//
//	"info depth 12 nodes 123456 nps 100000".
//
// Also all infos belonging to the pv should be sent together
// e.g. "info depth 2 score cp 214 time 1242 nodes 2124 nps 34928 pv e2e4 e7e5 g1f3"
// I suggest to start sending "currmove", "currmovenumber", "currline" and "refutation" only after one second
// to avoid too much traffic.
// Additional info:
//   - depth
//     search depth in plies
//   - seldepth
//     selective search depth in plies,
//     if the engine sends seldepth there must also a "depth" be present in the same string.
//   - time
//     the time searched in ms, this should be sent together with the pv.
//   - nodes
//     x nodes searched, the engine should send this info regularly
//   - pv  ...
//     the best line found
//   - multipv
//     this for the multi pv mode.
//     for the best move/pv add "multipv 1" in the string when you send the pv.
//     in k-best mode always send all k variants in k strings together.
//   - score
//   - cp
//     the score from the engine's point of view in centipawns.
//   - mate
//     mate in y moves, not plies.
//     If the engine is getting mated use negativ values for y.
//   - lowerbound
//     the score is just a lower bound.
//   - upperbound
//     the score is just an upper bound.
//   - currmove
//     currently searching this move
//   - currmovenumber
//     currently searching move number x, for the first move x should be 1 not 0.
//   - hashfull
//     the hash is x permill full, the engine should send this info regularly
//   - nps
//     x nodes per second searched, the engine should send this info regularly
//   - tbhits
//     x positions where found in the endgame table bases
//   - cpuload
//     the cpu usage of the engine is x permill.
//   - string
//     any string str which will be displayed be the engine,
//     if there is a string command the rest of the line will be interpreted as .
//   - refutation   ...
//     move  is refuted by the line  ... , i can be any number >= 1.
//     Example: after move d1h5 is searched, the engine can send
//     "info refutation d1h5 g6h5"
//     if g6h5 is the best answer after d1h5 or if g6h5 refutes the move d1h5.
//     if there is norefutation for d1h5 found, the engine should just send
//     "info refutation d1h5"
//     The engine should only send this if the option "UCI_ShowRefutations" is set to true.
//   - currline   ...
//     this is the current line the engine is calculating.  is the number of the cpu if
//     the engine is running on more than one cpu.  = 1,2,3....
//     if the engine is just using one cpu,  can be omitted.
//     If  is greater than 1, always send all k lines in k strings together.
//     The engine should only send this if the option "UCI_ShowCurrLine" is set to true.
type Info struct {
	CurrentMove       chess.Move
	PV                []chess.Move
	Score             Score
	Depth             int
	Seldepth          int
	Multipv           int
	Time              time.Duration
	Nodes             int
	CurrentMoveNumber int
	Hashfull          int
	NPS               int
	TBHits            int
	CPULoad           int
}

func (info *Info) copy() Info {
	out := *info
	out.PV = append([]chess.Move{}, info.PV...)
	return out
}

func copyInfoSlice(src []Info) []Info {
	if src == nil {
		return []Info{}
	}
	out := make([]Info, len(src))
	for idx, info := range src {
		out[idx] = info.copy()
	}
	return out
}

func parseInfoInt(field, value string) (int, error) {
	v, err := strconv.Atoi(value)
	if err != nil {
		return 0, fmt.Errorf("uci: invalid info %s %q: %w", field, value, err)
	}
	return v, nil
}

// assignIntField parses value as an integer and assigns it to the Info field
// identified by field. It returns true when the field was recognised.
func (info *Info) assignIntField(field, value string) (bool, error) {
	v, err := parseInfoInt(field, value)
	if err != nil {
		return false, err
	}
	switch field {
	case "depth":
		info.Depth = v
	case "seldepth":
		info.Seldepth = v
	case "multipv":
		info.Multipv = v
	case "cp":
		info.Score.CP = v
	case "nodes":
		info.Nodes = v
	case "currmovenumber":
		info.CurrentMoveNumber = v
	case "hashfull":
		info.Hashfull = v
	case "tbhits":
		info.TBHits = v
	case "nps":
		info.NPS = v
	case "cpuload":
		info.CPULoad = v
	default:
		return false, nil
	}
	return true, nil
}

func nextInfoToken(s string) (string, string, bool) {
	s = strings.TrimLeft(s, " ")
	if s == "" {
		return "", "", false
	}
	token, rest, found := strings.Cut(s, " ")
	if !found {
		return s, "", true
	}
	return token, rest, true
}

// Score corresponds to the "info"'s score engine output:
//   - score
//   - cp
//     the score from the engine's point of view in centipawns.
//   - mate
//     mate in y moves, not plies.
//     If the engine is getting mated use negativ values for y.
//   - lowerbound
//     the score is just a lower bound.
//   - upperbound
//     the score is just an upper bound.
//   - win
//     the probability value of a win from the engine's point of view
//   - draw
//     the probability value of a draw from the engine's point of view
//   - loss
//     the probability value of a loss from the engine's point of view
type Score struct {
	CP         int
	Mate       int
	LowerBound bool
	UpperBound bool
	Win        int
	Draw       int
	Loss       int
}

// WinPct returns the probability a given position can be converted into a
// win from the engine's perspective on a scale from 0.0->1.0. The engine
// must support the UCI_ShowWDL option and it must be set in order for this
// function to work.
func (score Score) WinPct() (float32, error) {
	total := score.Win + score.Draw + score.Loss
	if total == 0 {
		return 0.0, errMissingWdl
	}
	return float32(score.Win) / float32(total), nil
}

// DrawPct returns the probability a given position can be converted into a
// draw from the engine's perspective on a scale from 0.0->1.0. The engine
// must support the UCI_ShowWDL option and it must be set in order for this
// function to work.
func (score Score) DrawPct() (float32, error) {
	total := score.Win + score.Draw + score.Loss
	if total == 0 {
		return 0.0, errMissingWdl
	}
	return float32(score.Draw) / float32(total), nil
}

// LossPct returns the probability a given position can be converted into a
// draw from the engine's perspective on a scale from 0.0->1.0. The engine
// must support the UCI_ShowWDL option and it must be set in order for this
// function to work.
func (score Score) LossPct() (float32, error) {
	total := score.Win + score.Draw + score.Loss
	if total == 0 {
		return 0.0, errMissingWdl
	}
	return float32(score.Loss) / float32(total), nil
}

// UnmarshalText implements the encoding.TextUnmarshaler interface and parses.
// data like the following:
// info depth 24 seldepth 32 multipv 1 score cp 29 wdl 791 209 0 nodes 5130101 nps 819897 hashfull 967 tbhits 0 time 6257 pv d2d4.
func (info *Info) UnmarshalText(text []byte) error {
	line := string(text)
	token, rest, ok := nextInfoToken(line)
	if !ok || token != "info" {
		return fmt.Errorf("uci: invalid info line %s", line)
	}
	ref := ""
	var (
		s        string
		nextRest string
	)
	for {
		s, nextRest, ok = nextInfoToken(rest)
		if !ok {
			break
		}
		rest = nextRest

		switch s {
		case "score":
			continue
		case "lowerbound":
			info.Score.LowerBound = true
			continue
		case "upperbound":
			info.Score.UpperBound = true
			continue
		}
		if ref == "" {
			ref = s
			continue
		}
		var err error
		if ref == "wdl" {
			rest, err = info.assignWDL(s, rest, line)
		} else {
			err = info.assignValue(ref, s)
		}
		if err != nil {
			return err
		}
		if ref != "pv" {
			ref = ""
		}
	}
	return nil
}

// assignWDL parses the three values of a wdl score, of which win is the first
// and the other two are read from rest. It returns what follows them.
func (info *Info) assignWDL(win, rest, line string) (string, error) {
	draw, drawRest, ok := nextInfoToken(rest)
	if !ok {
		return "", fmt.Errorf("uci: truncated wdl score: %s", line)
	}
	loss, afterLoss, ok := nextInfoToken(drawRest)
	if !ok {
		return "", fmt.Errorf("uci: truncated wdl score: %s", line)
	}

	var err error
	info.Score.Win, err = parseInfoInt("wdl win", win)
	if err != nil {
		return "", err
	}
	info.Score.Draw, err = parseInfoInt("wdl draw", draw)
	if err != nil {
		return "", err
	}
	info.Score.Loss, err = parseInfoInt("wdl loss", loss)
	if err != nil {
		return "", err
	}
	return afterLoss, nil
}

// assignValue sets the field named by the info keyword ref from the value s.
func (info *Info) assignValue(ref, s string) error {
	switch ref {
	case "mate":
		v, err := parseInfoInt("mate", s)
		if err != nil {
			return err
		}
		info.Score.Mate = v
	case "time":
		v, err := parseInfoInt("time", s)
		if err != nil {
			return err
		}
		info.Time = time.Millisecond * time.Duration(v)
	case "currmove":
		raw, err := chess.UCI().DecodeRaw(s)
		if err != nil {
			return fmt.Errorf("uci: invalid info currmove %q: %w", s, err)
		}
		info.CurrentMove = raw.Move()
	case "pv":
		raw, err := chess.UCI().DecodeRaw(s)
		if err != nil {
			return fmt.Errorf("uci: invalid info pv move %q: %w", s, err)
		}
		info.PV = append(info.PV, raw.Move())
	default:
		if _, err := info.assignIntField(ref, s); err != nil {
			return err
		}
	}
	return nil
}
