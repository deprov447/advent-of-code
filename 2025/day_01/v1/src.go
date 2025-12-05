package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

var constants = struct {
	initialPosition    int
	totalNumberOfTicks int
}{
	initialPosition:    50,
	totalNumberOfTicks: 100,
}

type Direction rune

var direction = struct {
	Left  Direction
	Right Direction
}{
	Left:  'L',
	Right: 'R',
}

func main() {
	inp, _ := os.ReadFile("input.txt")
	inpLines := strings.Split(string(inp), "\n")
	res := countZeroPositions(inpLines)
	fmt.Println(res)
}

func parseLine(line string) (Direction, int) {
	dir := Direction([]rune(line)[0])
	numberOfTicks, _ := strconv.Atoi(line[1:])
	return dir, numberOfTicks
}

func countZeroPositions(lines []string) int {
	res := 0
	currentPosition := constants.initialPosition
	for _, line := range lines {
		dir, numberOfTicks := parseLine(line)
		switch dir {
		case direction.Left:
			currentPosition -= numberOfTicks
		case direction.Right:
			currentPosition += numberOfTicks
		}
		currentPosition %= constants.totalNumberOfTicks
		if currentPosition == 0 {
			res++
		}
	}

	return res
}
