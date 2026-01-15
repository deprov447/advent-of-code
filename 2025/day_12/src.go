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
	area := func(shape []string) int {
		cnt := 0
		for _, line := range shape {
			for _, ch := range line {
				if ch == '#' {
					cnt++
				}
			}
		}
		return cnt
	}

	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n\n")
	shapesRaw := inpS[:len(inpS)-1]
	regions := strings.Split(inpS[len(inpS)-1], "\n")

	var shapes [][]string
	for _, shape := range shapesRaw {
		shapes = append(shapes, strings.Split(strings.Split(shape, ":\n")[1], "\n"))
	}
	dp_orientation = make(map[string][][]string)

	cntRegions := 0
	for i, region := range regions {
		var shapesList [][]string
		shapeArea := 0
		for shapeNumber, wishS := range strings.Split(strings.TrimSpace(strings.Split(region, ":")[1]), " ") {
			wish, _ := strconv.Atoi(wishS)
			shapeArea += wish * area(shapes[shapeNumber])
			for range wish {
				shapesList = append(shapesList, shapes[shapeNumber])
			}
		}

		dim := strings.Split(strings.Split(region, ":")[0], "x")
		l, _ := strconv.Atoi(dim[0])
		b, _ := strconv.Atoi(dim[1])
		totalArea := l * b
		grid := make([][]bool, l)
		for i := range grid {
			grid[i] = make([]bool, b)
		}

		fmt.Printf("region %d starting", i+1)
		if totalArea >= shapeArea && canFitAllShapes(grid, shapesList, 0) {
			fmt.Print("... completed: true\n")
			cntRegions++
		} else {
			fmt.Print("... completed: false\n")
		}
	}

	// var test []string
	// test = append(test, "ABC")
	// test = append(test, "DEF")
	// test = append(test, "GHI")
	// rotateMatrix(test)

	fmt.Println(cntRegions)
}

func canFitAllShapes(oldgrid [][]bool, shapes [][]string, idx int) bool {
	if idx == len(shapes) {
		return true
	}

	grid := make([][]bool, len(oldgrid))
	for i := range oldgrid {
		grid[i] = make([]bool, len(oldgrid[i]))
		copy(grid[i], oldgrid[i])
	}

	for _, shape := range orientation(shapes[idx]) {
		for i := 0; i < len(grid)-len(shape)+1; i++ {
			for j := 0; j < len(grid[0])-len(shape[0])+1; j++ {
				if can, newGrid := canFitDoFit(grid, shape, i, j); can {
					if canFitAllShapes(newGrid, shapes, idx+1) {
						return true
					}
				}
			}
		}

	}
	return false
}

func rotateMatrix(shapeS []string) []string {
	var shape [][]rune
	for _, line := range shapeS {
		shape = append(shape, []rune(line))
	}
	for i := 0; i < len(shape); i++ {
		for j := i + 1; j < len(shape[i]); j++ {
			shape[i][j], shape[j][i] = shape[j][i], shape[i][j]
		}
	}
	var res []string
	for _, line := range shape {
		slices.Reverse(line)
		res = append(res, string(line))
	}

	return res
}

var dp_orientation map[string][][]string

func orientation(_shape []string) [][]string {
	strRep := func(strarr []string) string { return strings.Join(strarr, ",") }
	if res, ok := dp_orientation[strRep(_shape)]; ok {
		return res
	}

	var res [][]string

	shape := make([]string, len(_shape))
	copy(shape, _shape)

	allKeys := make(map[string]bool)
	addToRes := func(strarr []string) {
		newstr := strRep(strarr)
		if _, value := allKeys[newstr]; !value {
			allKeys[newstr] = true
			cp := make([]string, len(strarr))
			copy(cp, strarr)
			res = append(res, cp)
		}
	}

	reverseString := func(s string) string {
		rs := []rune(s)
		slices.Reverse(rs)
		return string(rs)
	}

	for range 4 {
		addToRes(shape)
		shape = rotateMatrix(shape)
	}

	for i := range shape {
		shape[i] = reverseString(shape[i])
	}

	for range 4 {
		addToRes(shape)
		shape = rotateMatrix(shape)
	}
	dp_orientation[strRep(_shape)] = res
	return res
}

func canFitDoFit(grid [][]bool, shape []string, si, sj int) (bool, [][]bool) {
	for i := range shape {
		for j := 0; j < len(shape[i]); j++ {
			gi := si + i
			gj := sj + j
			if gi >= len(grid) || gj >= len(grid[0]) {
				return false, nil
			}
			if shape[i][j] == '#' && grid[gi][gj] {
				return false, nil
			}
		}
	}

	newGrid := make([][]bool, len(grid))
	for i := range grid {
		newGrid[i] = make([]bool, len(grid[i]))
		copy(newGrid[i], grid[i])
	}
	for i := range shape {
		for j := 0; j < len(shape[i]); j++ {
			gi := si + i
			gj := sj + j
			if shape[i][j] == '#' {
				newGrid[gi][gj] = true
			}
		}
	}
	return true, newGrid
}

/*
1 2 3
4 5 6
7 8 9

7 4 1
8 5 2
9 6 3

9 8 7
6 5 4
3 2 1

3 6 9
2 5 8
1 4 7

-----

7 8 9
4 5 6
1 2 3

1 4 7
2 5 8
3 6 9

3 2 1
6 5 4
9 8 7

9 6 3
8 5 2
9 4 1

-----



*/
