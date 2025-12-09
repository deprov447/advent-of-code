package main

import (
	"flag"
	"fmt"
	"math"
	"os"
	"strconv"
	"strings"
)

func main() {
	// isV2 := flag.Bool("v2", false, "is v2 of question")
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	grid := make([][2]int, len(inpS))
	for i, line := range inpS {
		for j, num := range strings.Split(line, ",") {
			grid[i][j], _ = strconv.Atoi(num)
		}
	}
	output := solve(grid)
	fmt.Println(output)
}

func solve(grid [][2]int) int {
	largestArea := 0
	for i := 0; i < len(grid); i++ {
		for j := i + 1; j < len(grid); j++ {
			largestArea = max(largestArea, findArea(&grid[i], &grid[j]))
		}
	}
	return largestArea
}

func findArea(pointA, pointB *[2]int) int {
	xa := &pointA[0]
	ya := &pointA[1]
	xb := &pointB[0]
	yb := &pointB[1]
	length := math.Abs(float64(*xa - *xb + 1))
	breadth := math.Abs(float64(*ya - *yb + 1))
	return int(length * breadth)
}
