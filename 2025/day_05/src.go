package main

import (
	"flag"
	"fmt"
	"os"
	"slices"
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
	output := solve(ranges, ingredients, *isV2)
	fmt.Println(output)
}

func solve(ranges [][2]int, ingredients []int, isV2 bool) int {
	cnt := 0
	if isV2 {
		mergedRanges := mergeIntervals(ranges)
		for _, freshRange := range mergedRanges {
			// fmt.Printf("-- start: %d, end: %d\n", freshRange[0], freshRange[1])
			cnt += freshRange[1] - freshRange[0] + 1
		}
		return cnt
	}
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

func mergeIntervals(ranges [][2]int) [][2]int {
	slices.SortFunc(ranges, func(a, b [2]int) int {
		if a[0] < b[0] {
			return -1
		} else if a[0] == b[0] {
			if a[1] < b[1] {
				return -1
			}
			return +1
		}
		return +1
	})

	var res [][2]int
	start := ranges[0][0]
	end := ranges[0][1]
	for _, freshRange := range ranges {
		currentStart := freshRange[0]
		currentEnd := freshRange[1]
		// fmt.Printf("start: %d, end: %d\n", currentStart, currentEnd)
		if currentStart > end {
			res = append(res, [2]int{start, end})
			start = currentStart
			end = currentEnd
		} else if currentEnd > end {
			end = currentEnd
		}
	}
	res = append(res, [2]int{start, end})
	return res
}
