package main

import (
	"flag"
	"fmt"
	"math"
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
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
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
		if currentPosition < 0 && -1*currentPosition != numberOfTicks {
			res++
		}
		res += int(int(math.Abs(float64(currentPosition))) / constants.totalNumberOfTicks)
		if currentPosition == 0 {
			res++
		}
		currentPosition %= constants.totalNumberOfTicks
		if currentPosition < 0 {
			currentPosition += constants.totalNumberOfTicks
		}
	}

	return res
}
