package chess_test

import (
	"context"
	"io"
	"slices"
	"strings"
	"testing"
	"testing/iotest"

	"github.com/corentings/chess/v3"
)

// A tagless game preceded by a comment that contains a '1' must not be dropped,
// and input without any tag or "1." at line start must not panic, however the
// reader splits the data.
func TestPGNRecordsTaglessGameAfterLeadingComment(t *testing.T) {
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
			name:  "semicolon comment with digit and CRLF",
			input: "; Round 1\r\n1. e4 e5 *\r\n",
			want:  []string{"1. e4 e5 *"},
		},
		{
			name:  "semicolon comment before two games",
			input: "; Round 1\n1. e4 *\n\n1. d4 *\n",
			want:  []string{"1. e4 *", "1. d4 *"},
		},
		{
			name:  "brace comment with digit is kept",
			input: "{ Round 1 }\n1. e4 e5 2. Nf3 *\n",
			want:  []string{"{ Round 1 }\n1. e4 e5 2. Nf3 *"},
		},
		{
			name:  "digit at end of input without a game",
			input: "; note 1",
			want:  nil,
		},
	}
	readers := map[string]func(string) io.Reader{
		"whole":     func(s string) io.Reader { return strings.NewReader(s) },
		"byte wise": func(s string) io.Reader { return iotest.OneByteReader(strings.NewReader(s)) },
	}

	for _, tt := range tests {
		for readerName, newReader := range readers {
			t.Run(tt.name+"/"+readerName, func(t *testing.T) {
				var got []string
				for record, err := range chess.PGNRecords(context.Background(), newReader(tt.input)) {
					if err != nil {
						t.Fatalf("PGNRecords error: %v", err)
					}
					got = append(got, record.Raw)
				}
				if !slices.Equal(got, tt.want) {
					t.Fatalf("records = %q, want %q", got, tt.want)
				}
			})
		}
	}
}
