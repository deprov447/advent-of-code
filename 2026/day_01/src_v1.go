package main

import (
	"os"
	"strings"
	"flag"
	"fmt"
	"strconv"
) 

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpStr := strings.Split(string(inp), "\n")

	frequencyMap := make(map[string]int)
	for _, numStr := range inpStr {
		frequencyMap[numStr] += 1
	}

	product := 1
	cnt := 3
	for range cnt {
		largestFreq := -1
		largestFreqNum := -1
		for numStr, freq := range frequencyMap {
			if freq > largestFreq {
				largestFreq = freq
				largestFreqNum, _ = strconv.Atoi(numStr)
			}
		} 
		product *= largestFreqNum
		delete(frequencyMap, strconv.Itoa(largestFreqNum))
	}

	fmt.Println(product)
}
