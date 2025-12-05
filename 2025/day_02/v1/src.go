package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	inp, _ := os.ReadFile("input.txt")
	output := processInp(inp)
	fmt.Println(output)
}

func processInp(inp []byte) int {
	res := 0
	idRanges := strings.Split(string(inp), ",")
	for _, idRange := range idRanges {
		start, _ := strconv.Atoi(strings.Split(idRange, "-")[0])
		end, _ := strconv.Atoi(strings.Split(idRange, "-")[1])
		// fmt.Printf("starts: %d, end: %d\n", start, end)
		for i := start; i <= end; i++ {
			if isInvalidId(i) {
				// fmt.Printf("%d is invalid\n", i)
				res += i
			}
		}
	}
	return res
}

func isInvalidId(id int) bool {
	sId := strconv.Itoa(id)
	if len(sId)%2 == 0 {
		if sId[:(len(sId)/2)] == sId[len(sId)/2:] {
			return true
		}
	}
	return false
}
