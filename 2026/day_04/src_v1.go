package main

import (
	"os"
	"strings"
	"flag"
	"fmt"
) 

func uniqueChars (str string) int {
	set := make(map[string]bool)
	for _, char := range strings.Split(str, ""){
		if string(char) == "?" {
			continue
		}
		set[char] = true
	}
	return len(set)
}

func minInstructions (barcode string) int {
	for cand:=uniqueChars(barcode); cand <= len(barcode); cand+=1 {
		if cand == 0 {
			return 1
		}
		candNotPossible := false
		positionMap := make(map[int]string)
		for i := range len(barcode){
			if string(barcode[i]) == "?" {
				continue
			}
			pos := i%cand
			if char, exists := positionMap[pos]; exists && char != string(barcode[i]) {
				candNotPossible = true
				break
			}
			positionMap[pos] = string(barcode[i])
		}
		if candNotPossible == false {
			return cand
		}
	}
	return len(barcode)
} 

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpStr := strings.Split(string(inp), "\n")
	inpStr = inpStr[:len(inpStr)-1]

	cnt := 0
	for _, barcode := range inpStr {
		instructions := minInstructions(barcode)
		fmt.Println(instructions)
		cnt += instructions
	}

	fmt.Println(cnt)
}
