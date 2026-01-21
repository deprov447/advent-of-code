package main

import (
	"flag"
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	banks := strings.Split(string(inp), "\n")

	output := solve(banks)
	fmt.Println(output)
}

func solve(banks []string) int {
	res := 0
	for _, bank := range banks {
		res += maxSubsequence([]rune(bank), 12)
	}
	return res
}

func maxSubsequence(bank []rune, size int) int {
	start := 0
	end := len(bank) - size
	resI := make([]int, 0)

	for digit := range size {
		for eleToFind := 9; eleToFind >= 0; eleToFind-- {
			for i := start; i <= end; i++ {
				if num, _ := strconv.Atoi(string(bank[i])); num == eleToFind {
					resI = append(resI, eleToFind)
					start = i + 1
					end++
					break
				}
			}
			if len(resI) == digit+1 && resI[digit] == eleToFind {
				break
			}
		}
	}

	var resRune []rune
	for _, num := range resI {
		resRune = append(resRune, []rune(strconv.Itoa(num))...)
	}
	res, _ := strconv.Atoi(string(resRune))

	return res
}
