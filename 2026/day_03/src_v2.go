package main

import (
	"os"
	"strings"
	"flag"
	"fmt"
) 

func isSquare (grid [][]string, i, j, side int) bool {
	return (
		grid[i][j] == "#" &&
		grid[i+side][j] == "#" &&
		grid[i][j+side] == "#" &&
		grid[i+side][j+side] == "#")
} 

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpStr := strings.Split(string(inp), "\n")
	inpStr = inpStr[:len(inpStr)-1]

	grid := make([][]string, len(inpStr))

	for i, rowStr := range inpStr {
		row := strings.Split(rowStr, "")
		grid[i] = row
	}

	fmt.Println(len(grid))
	fmt.Println(len(grid[2]))
	fmt.Println(grid[1][2])

	cnt := 0

	for i := range len(grid) {
		for j := range len(grid[i]) {
			for side := 1; side <= len(grid); side += 1 {
				if i+side >= len(grid) || j+side >= len(grid[0]) {
					break;
				}
				if isSquare(grid, i, j, side) {
					cnt += 1
				}
			}
		}
	}

	fmt.Println(cnt)
}
