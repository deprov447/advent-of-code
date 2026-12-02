package main

import (
	"fmt"
	"flag"
	"os"
)

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpStr := string(inp)

	ring := map[string]int{"r":1,"o":2,"y":3,"g":4,"b":5,"v":6}

	currentPos := "r"
	res := 0
	for i := range len(inpStr)-1 {
		nextPos := string(inpStr[i])
		dis := ring[nextPos]-ring[currentPos]
		if dis <= 0 {
			dis += 6
		}
		fmt.Println(nextPos)
		fmt.Println(dis)
		res += dis
		currentPos = nextPos
	}

	fmt.Println(res)
}
