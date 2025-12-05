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
		fmt.Printf("starts: %d, end: %d\n", start, end)
		for i := start; i <= end; i++ {
			if isInvalidId(i) {
				fmt.Printf("%d is invalid\n", i)
				res += i
			}
		}
	}
	return res
}

func isInvalidId(id int) bool {
	sId := strconv.Itoa(id)
	for i := 2; i <= len(sId); i++ {
		if len(sId)%i != 0 {
			continue
		}
		substrLen := len(sId) / i
		baseSubstr := sId[:substrLen]
		flag := true
		for j := substrLen; j < len(sId); j += substrLen {
			substr := sId[j : j+substrLen]
			if substr != baseSubstr {
				flag = false
				break
			}
		}
		if flag {
			return true
		}
	}
	return false
}
