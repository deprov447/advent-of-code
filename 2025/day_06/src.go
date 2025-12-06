package main

import (
	"flag"
	"fmt"
	"os"
	"regexp"
	"strconv"
	"strings"
)

func main() {
	isV2 := flag.Bool("v2", false, "is v2 of question")
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()
	fmt.Println("is v2: ", *isV2)

	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	grid := make([][]string, len(inpS))
	for i, line := range inpS {
		line = strings.TrimSpace(line)
		m := regexp.MustCompile(` +`)
		grid[i] = strings.Split(m.ReplaceAllString(line, " "), " ")
	}

	output := solve(grid)
	fmt.Println(output)
}

func solve(grid [][]string) int {
	res := 0
	for j := 0; j < len(grid[0]); j++ {
		addOp := grid[len(grid)-1][j] == "+"
		resInd := 1
		if addOp {
			resInd = 0
		}
		for i := 0; i < len(grid)-1; i++ {
			num, _ := strconv.Atoi(grid[i][j])
			if addOp {
				resInd += num
			} else {
				resInd *= num
			}
		}

		res += resInd
	}
	return res
}
