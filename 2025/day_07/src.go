package main

import (
	"flag"
	"fmt"
	"os"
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
	grid := make([][]rune, 0)
	for _, line := range inpS {
		// fmt.Println(line, i)
		grid = append(grid, []rune(line))
	}
	if *isV2 {
		output = dfs(grid, -100, 0)
	} else {
		output = solve(grid)
	}
	fmt.Println(output)
}

func solve(grid [][]rune) int {
	cnt := 0
	for i, ch := range grid[0] {
		if ch == 'S' {
			grid[0][i] = '|'
			break
		}
	}
	for row := 1; row < len(grid); row++ {
		for col := range grid[row] {
			if grid[row-1][col] == '|' {
				if grid[row][col] == '^' {
					cnt++
					if col-1 >= 0 && grid[row][col-1] != '^' {
						grid[row][col-1] = '|'
					}
					if col+1 < len(grid[0]) && grid[row][col+1] != '^' {
						grid[row][col+1] = '|'
					}
				} else {
					grid[row][col] = '|'
				}
			}
		}
	}
	return cnt
}

type key struct {
	pos   int
	layer int
}

var dp = make(map[key]int)

func dfs(grid [][]rune, pos int, layer int) int {
	if pos == -100 {
		for i, ch := range grid[0] {
			if ch == 'S' {
				pos = i
				break
			}
		}
		return dfs(grid, pos, layer+1)
	}
	if layer == len(grid) {
		return 1
	}
	if val, isPresent := dp[key{pos, layer}]; isPresent {
		return val
	}
	// fmt.Printf("layer is %d pos is %d\n", layer, pos)
	if grid[layer][pos] == '^' {
		res := dfs(grid, pos-1, layer+1) + dfs(grid, pos+1, layer+1)
		dp[key{pos, layer}] = res
		return res
	}
	res := dfs(grid, pos, layer+1)
	dp[key{pos, layer}] = res
	return res
}
