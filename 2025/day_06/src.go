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

	output := 0
	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	grid := make([][]string, len(inpS))
	if !*isV2 {
		for i, line := range inpS {
			line = strings.TrimSpace(line)
			m := regexp.MustCompile(` +`)
			grid[i] = strings.Split(m.ReplaceAllString(line, " "), " ")
		}
		output = solve(grid)
	} else {
		output = solveV2(inpS)
	}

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

func solveV2(grid []string) int {
	res := 0
	problems, operations := getProblems(grid)
	for i, problem := range problems {
		res += solveProblem(problem, operations[i])
	}
	return res
}

func getProblems(grid []string) ([][]string, []bool) {
	problems := make([][]string, 0)
	operations := make([]bool, 0)
	startCol := 0
	for col := 0; col < len(grid[0]); col++ {
		if isColumnEmpty(grid, col) {
			problem, operation := getProblem(grid, startCol, col)
			problems = append(problems, problem)
			operations = append(operations, operation)
			startCol = col + 1
		}
	}
	problem, operation := getProblem(grid, startCol, len(grid[0])-1)
	problems = append(problems, problem)
	operations = append(operations, operation)
	return problems, operations
}

func isColumnEmpty(grid []string, col int) bool {
	for _, line := range grid {
		if line[col] != ' ' {
			return false
		}
	}
	return true
}

func getProblem(grid []string, startCol int, endCol int) ([]string, bool) {
	problem := make([]string, 0)
	for _, line := range grid[:len(grid)-1] {
		problem = append(problem, line[startCol:endCol+1])
	}
	return problem, strings.TrimSpace(grid[len(grid)-1][startCol:endCol]) == "+"

}

func solveProblem(problem []string, isAddOp bool) int {
	res := 1
	if isAddOp {
		res = 0
	}

	for col := 0; col < len(problem[0]); col++ {
		numStr := ""
		for row := 0; row < len(problem); row++ {
			numStr += string(problem[row][col])
		}
		numStr = strings.TrimSpace(numStr)
		if numStr != "" {
			num, _ := strconv.Atoi(numStr)
			if isAddOp {
				res += num
			} else {
				res *= num
			}
		}
	}

	return res
}
