# opening

**opening** provides interactivity to opening books such as [Encyclopaedia of Chess Openings](https://en.wikipedia.org/wiki/Encyclopaedia_of_Chess_Openings) (ECO) which is loadable from the package.  Source: https://github.com/lichess-org/chess-openings

## Visual

Advance Variation subtree of the French Defense:

![subtree](test.png)

## Example

```go   
package main

import (
    "fmt"

    "github.com/corentings/chess/v3"
    "github.com/corentings/chess/v3/opening"
)

func main(){
    g := chess.NewGame()
	g.MoveText("e4", chess.SAN(), nil)
	g.MoveText("e6", chess.SAN(), nil)

	// print French Defense
	book, err := opening.DefaultBook()
	if err != nil {
		panic(err)
	}
	o := book.Find(g.Moves())
	fmt.Println(o.Title())
}
```