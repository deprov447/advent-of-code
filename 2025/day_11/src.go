package main

import (
	"flag"
	"fmt"
	"os"
	"strings"
)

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

func main() {
	// isV2 := flag.Bool("v2", false, "is v2 of question")
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	G := make(map[string][]string)
	for _, line := range inpS {
		from := strings.Split(line, ":")[0]
		to := strings.Split(strings.TrimSpace(strings.Split(line, ":")[1]), " ")
		G[from] = to
	}
	fmt.Println(G)
	output := solve(G)
	fmt.Println(output)
}

// TODO: understand more about this. Didn't understand fully, its just chatgpt soln
func solve(G map[string][]string) int {
	// toposort
	indeg := make(map[string]int)
	for _, v := range G {
		for _, node := range v {
			indeg[node] += 1
		}
	}

	var q Queue[string]
	for node := range G {
		if indeg[node] == 0 {
			q.push(node)
		}
	}

	toposort := make([]string, 0)
	for !q.empty() {
		top := q.top()
		q.pop()
		toposort = append(toposort, top)
		for _, node := range G[top] {
			indeg[node]--
			if indeg[node] == 0 {
				q.push(node)
			}
		}
	}

	// DP with bitmask
	dp := make(map[string][4]int)
	dp["svr"] = [4]int{1, 0, 0, 0}

	for _, from := range toposort {
		for mask := range 4 {
			ways := dp[from][mask]
			if ways == 0 {
				continue
			}

			for _, to := range G[from] {
				newMask := mask
				switch to {
				case "dac":
					newMask |= 1
				case "fft":
					newMask |= 2
				}
				prev := dp[to]
				prev[newMask] += ways
				dp[to] = prev
			}
		}
	}

	return dp["out"][3]
}
