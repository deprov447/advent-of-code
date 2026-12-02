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
	bestcase := "rvbgyo"
	freqMap := make(map[string]int)

	for i := range len(inpStr)-1 {
		char := string(inpStr[i])
		freqMap[char] += 1
	}

	res := 0
	lastPos := "r"
	for i := range len(bestcase){
		char := string(bestcase[i])
		numItems := freqMap[char]
		if(numItems != 0){
			res += 6*(numItems-1)
			dis := ring[char] - ring[lastPos]
			if dis <= 0 {
				dis += 6
			}
			res += dis
			lastPos = char
		}
	}

	fmt.Println(res)
}
