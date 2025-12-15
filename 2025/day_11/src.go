package main

import (
	"flag"
	"fmt"
	"os"
	"strings"
)

var dp map[string]int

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
	dp = make(map[string]int)
	output := dfs(G, "you")
	fmt.Println(output)
}

func dfs(G map[string][]string, node string) int {
	if node == "out" {
		return 1
	}
	if val, ok := dp[node]; ok {
		return val
	}

	sum := 0
	for _, neigh := range G[node] {
		sum += dfs(G, neigh)
	}
	dp[node] = sum
	return sum
}
