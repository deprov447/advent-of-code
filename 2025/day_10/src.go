package main

import (
	"flag"
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	// isV2 := flag.Bool("v2", false, "is v2 of question")
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	output := 0
	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	for i, line := range inpS {
		finalState := strings.Split(line, "]")[0][1:]

		var joltages []int
		joltageTemp := strings.Split(line, "{")[1]
		joltageTemp = joltageTemp[:len(joltageTemp)-1]
		for _, joltageStr := range strings.Split(joltageTemp, ",") {
			joltage, _ := strconv.Atoi(joltageStr)
			joltages = append(joltages, joltage)
		}

		buttonCombsStr := strings.Split(strings.TrimSpace(strings.Split(strings.Split(line, "]")[1], "{")[0]), " ")
		var buttonCombs [][]int
		for _, buttonCombStr := range buttonCombsStr {
			buttonCombStr = buttonCombStr[1 : len(buttonCombStr)-1]
			var buttonComb []int
			for _, buttonStr := range strings.Split(buttonCombStr, ",") {
				button, _ := strconv.Atoi(buttonStr)
				buttonComb = append(buttonComb, button)
			}
			buttonCombs = append(buttonCombs, buttonComb)
		}

		machine := Machine{
			finalState:  finalState,
			joltages:    joltages,
			buttonCombs: buttonCombs,
		}

		res, isPossible := solve(machine)
		if !isPossible {
			panic("is not possible")
		} else {
			fmt.Printf("for %d, res is %d\n", i, res)
		}
		output += res

	}
	fmt.Println(output)
}

type Machine struct {
	finalState  string
	buttonCombs [][]int
	joltages    []int
}

type Queue[T any] struct {
	pushCnt int
	qvar    []T
}

func (q *Queue[T]) push(ele T) {
	q.pushCnt++
	q.qvar = append(q.qvar, ele)
}
func (q *Queue[T]) pop() {
	q.qvar = q.qvar[1:]
}
func (q *Queue[T]) top() T {
	return q.qvar[0]
}
func (q *Queue[T]) empty() bool {
	return len(q.qvar) == 0
}

func solve(machine Machine) (int, bool) {
	var q Queue[[][]int]
	q.push([][]int{machine.joltages, {0}})
	for !q.empty() {
		node := q.top()[0]
		cnt := q.top()[1][0]
		// fmt.Println(cnt)
		q.pop()
		neighs, isAllZero := getNeighbours(node, machine.buttonCombs)
		if isAllZero {
			return cnt + 1, true
		}
		for _, neigh := range neighs {
			q.push([][]int{neigh, {cnt + 1}})
		}
	}

	return -1, false
}

func isZero(joltages []int) bool {
	for i := range joltages {
		if joltages[i] != 0 {
			return false
		}
	}
	return true
}

func getNeighbours(node []int, buttonCombs [][]int) ([][]int, bool) {
	var res [][]int
	for _, buttonComb := range buttonCombs {
		state := make([]int, len(node))
		copy(state, node)
		dontInsert := false
		isAllZero := true
		for _, num := range buttonComb {
			state[num]--
			if state[num] != 0 {
				isAllZero = false
			}
			if state[num] < 0 {
				dontInsert = true
				break
			}
		}
		if isAllZero && isZero(state) {
			return res, true
		}
		if !dontInsert {
			res = append(res, state)
		}
	}
	return res, false
}

// func solve(machine Machine) (int, bool) {
// 	var combinations [][][]int
// 	generateCombinations(&machine.buttonCombs, &combinations, 0)
// 	if len(combinations) != int(math.Pow(float64(2), float64(len(machine.buttonCombs)))) {
// 		panic("something wrong with combinations")
// 	}
// 	for _, combination := range combinations {
// 		if isValidCombination(machine.finalState, combination) {
// 			return len(combination), true
// 		}
// 	}
// 	return -1, false
// }

// func generateCombinations[anytype any](arr *[]anytype, res *[][]anytype, pos int) {
// 	if pos == len(*arr) {
// 		*res = append(*res, []anytype{})
// 		return
// 	}
// 	generateCombinations(arr, res, pos+1)
// 	prevCombinations := res
// 	for _, combination := range *prevCombinations {
// 		newCombination := append(combination, (*arr)[pos])
// 		*res = append(*res, newCombination)
// 	}
// }

// func isValidCombination(finalState string, combination [][]int) bool {
// 	initialState := []rune(strings.Repeat(".", len(finalState)))
// 	for _, switches := range combination {
// 		for _, _switch := range switches {
// 			if initialState[_switch] == '.' {
// 				initialState[_switch] = '#'
// 			} else {
// 				initialState[_switch] = '.'
// 			}
// 		}
// 	}

// 	return string(initialState) == finalState
// }
