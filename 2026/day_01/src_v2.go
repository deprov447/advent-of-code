package main

import (
	"os"
	"strings"
	"flag"
	"fmt"
	"strconv"
	"math"
) 

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpStr := strings.Split(string(inp), "\n")

	frequencyMap := make(map[string]int)
	for _, numStr := range inpStr {
		if numStr != "" {
		  frequencyMap[numStr] += 1
		}
	}

	product := 1
	cnt := 3
	for range cnt {
		smallestFreq := math.MaxInt
		smallestFreqNum := -1
		for numStr, freq := range frequencyMap {
		if freq < smallestFreq {
				smallestFreq = freq
				smallestFreqNum, _ = strconv.Atoi(numStr)
			}
		} 
		product *= smallestFreqNum 
		delete(frequencyMap, strconv.Itoa(smallestFreqNum))
	}

	fmt.Println(product)
}
