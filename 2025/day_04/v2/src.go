package main

import (
	"fmt"
	"os"
	"strings"
)

func main() {
	inputFilePath := os.Args[1]
	inp, _ := os.ReadFile(inputFilePath)
	gridS := strings.Split(string(inp), "\n")
	grid := make([][]rune, len(gridS))
	for i, s := range gridS {
		grid[i] = []rune(s)
	}

	output := solve(grid)
	fmt.Println(output)
}

func solve(grid [][]rune) int {
	cnt := 0
	prevCnt := -1
	for true {
		for i := range grid {
			for j, ele := range grid[i] {
				if ele == '@' && isForkable(grid, i, j) {
					cnt++
				}
			}
		}
		if cnt == prevCnt {
			break
		}
		prevCnt = cnt
	}
	return cnt
}

func isForkable(grid [][]rune, i int, j int) bool {
	var neigh = [][2]int{
		{-1, -1}, {-1, 0}, {-1, 1},
		{0, -1}, {0, 1},
		{1, -1}, {1, 0}, {1, 1},
	}

	cntAdjacentRolls := 0
	for _, nPos := range neigh {
		ni := i + nPos[0]
		nj := j + nPos[1]
		if ni >= 0 && nj >= 0 && ni < len(grid) && nj < len(grid[0]) && grid[ni][nj] == '@' {
			cntAdjacentRolls++
		}
	}
	if cntAdjacentRolls < 4 {
		grid[i][j] = 'x'
	}

	return cntAdjacentRolls < 4
}
