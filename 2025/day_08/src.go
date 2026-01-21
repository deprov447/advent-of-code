package main

import (
	"container/heap"
	"flag"
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	inpS := strings.Split(string(inp), "\n")
	points := make([]Point, len(inpS))
	for i, line := range inpS {
		pointRaw := strings.Split(line, ",")
		var point Point
		point.x, _ = strconv.Atoi(pointRaw[0])
		point.y, _ = strconv.Atoi(pointRaw[1])
		point.z, _ = strconv.Atoi(pointRaw[2])
		points[i] = point
	}
	output := solve(points)
	fmt.Println(output)
}

type Point struct {
	x, y, z int
}

func solve(points []Point) int {
	pq := make(PriorityQueue, 0)
	heap.Init(&pq)

	for i := 0; i < len(points); i++ {
		for j := i + 1; j < len(points); j++ {
			item := PQitem{
				pointPair: [2]int{i, j},
				priority:  findDistance(points, i, j),
			}
			heap.Push(&pq, &item)
		}
	}

	var u UnionFind
	u.Init(len(points))
	for pq.Len() > 0 {
		item := heap.Pop(&pq).(*PQitem)
		u.Union(item.pointPair[0], item.pointPair[1])
		if u.numComponents == 1 {
			return points[item.pointPair[0]].x * points[item.pointPair[1]].x
		}
	}

	return -1
}

var dp map[int]map[int]int

func findDistance(points []Point, i, j int) int {
	if len(dp) == 0 {
		dp = make(map[int]map[int]int)
	}
	if len(dp[i]) == 0 {
		dp[i] = make(map[int]int)
	}
	if _, ok := dp[i]; ok {
		if _, ok := dp[i][j]; ok {
			return dp[i][j]
		}
	}

	pointA, pointB := points[i], points[j]
	dp[i][j] = ((pointA.x-pointB.x)*(pointA.x-pointB.x) +
		(pointA.y-pointB.y)*(pointA.y-pointB.y) +
		(pointA.z-pointB.z)*(pointA.z-pointB.z))
	return dp[i][j]
}
