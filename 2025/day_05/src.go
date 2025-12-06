package main

import (
	"flag"
	"fmt"
	"os"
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
	var ranges [][2]int
	var ingredients []int
	queriesStart := false
	for _, line := range inpS {
		if line == "" {
			queriesStart = true
			continue
		}
		if !queriesStart {
			start, _ := strconv.Atoi(strings.Split(line, "-")[0])
			end, _ := strconv.Atoi(strings.Split(line, "-")[1])
			ranges = append(ranges, [2]int{start, end})
		} else {
			ingredient, _ := strconv.Atoi(line)
			ingredients = append(ingredients, ingredient)
		}
	}
	output := solve(ranges, ingredients)
	fmt.Println(output)
}

func solve(ranges [][2]int, ingredients []int) int {
	cnt := 0
	for _, ingredient := range ingredients {
		for _, freshRange := range ranges {
			if ingredient >= freshRange[0] && ingredient <= freshRange[1] {
				cnt++
				break
			}
		}
	}
	return cnt
}
