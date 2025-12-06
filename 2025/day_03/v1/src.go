package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	inputFilePath := os.Args[1]
	inp, _ := os.ReadFile(inputFilePath)
	output := processInput(inp)
	fmt.Println(output)
}

func processInput(inp []byte) int {
	res := 0
	banks := strings.Split(string(inp), "\n")
	for _, bank := range banks {
		num := maxSubsequence(bank)
		res += num
	}
	return res
}

func maxSubsequence(bank string) int {
	maxNum := 0
	maxDigitTillNow, _ := strconv.ParseInt(string(bank[0]), 10, 64)
	for i := 1; i < len(bank); i++ {
		digitNow, _ := strconv.ParseInt(string(bank[i]), 10, 64)
		num := int(10*maxDigitTillNow + digitNow)
		maxNum = max(maxNum, num)
		maxDigitTillNow = max(maxDigitTillNow, digitNow)
	}
	return maxNum
}
