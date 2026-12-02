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
	polygon := make([]Point, 0)
	for _, line := range inpS {
		x, _ := strconv.Atoi(strings.Split(line, ",")[0])
		y, _ := strconv.Atoi(strings.Split(line, ",")[1])
		point := Point{
			X: x,
			Y: y,
		}
		polygon = append(polygon, point)
	}
	output := solve(polygon)
	fmt.Println(output)
}

type Point struct {
	X, Y int
}

type Edge struct {
	A, B Point
}

func solve(polygon []Point) int {
	dpPoint = make(map[Point]bool)
	largestArea := 0
	for i := 0; i < len(polygon); i++ {
		for j := i + 1; j < len(polygon); j++ {
			pointA := polygon[i]
			pointB := polygon[j]
			pointC := Point{X: pointA.X, Y: pointB.Y}
			pointD := Point{X: pointB.X, Y: pointA.Y}

			if !pointInPolygon(polygon, pointC) || !pointInPolygon(polygon, pointD) {
				continue
			}

			rectangle := [4]Point{
				pointA,
				pointB,
				pointC,
				pointD,
			}

			allEdgeOutsideTheRectangle := true
			for i := range polygon {
				var polygonEdge Edge
				if i == len(polygon)-1 {
					polygonEdge = Edge{polygon[i], polygon[0]}
				} else {
					polygonEdge = Edge{polygon[i], polygon[i+1]}
				}
				isPassingThrough := isPassingThrough(polygonEdge, rectangle)
				if isPassingThrough {
					allEdgeOutsideTheRectangle = false
					break
				}
			}
			if allEdgeOutsideTheRectangle {
				largestArea = max(largestArea, findArea(pointA, pointB))
				// fmt.Print("points: ", pointA, pointB, pointC, pointD)
				// fmt.Println(", area: ", findArea(pointA, pointB))
			}
		}
	}
	return largestArea
}

func isPassingThrough(edge Edge, rectangle [4]Point) bool {
	xStartRec := min(rectangle[0].X, rectangle[1].X, rectangle[2].X, rectangle[3].X)
	xEndRec := max(rectangle[0].X, rectangle[1].X, rectangle[2].X, rectangle[3].X)
	yStartRec := min(rectangle[0].Y, rectangle[1].Y, rectangle[2].Y, rectangle[3].Y)
	yEndRec := max(rectangle[0].Y, rectangle[1].Y, rectangle[2].Y, rectangle[3].Y)
	if isHorizontal(edge) {
		yEdge := edge.A.Y
		if (yEdge >= yEndRec && yEdge >= yStartRec) || (yEdge <= yStartRec && yEdge <= yEndRec) {
			return false
		}
		xStartEdge := min(edge.A.X, edge.B.X)
		xEndEdge := max(edge.A.X, edge.B.X)
		if xStartEdge >= xStartRec && xStartEdge >= xEndRec {
			return false
		}
		if xEndEdge <= xStartRec && xEndEdge <= xEndRec {
			return false
		}
	} else {
		xEdge := edge.A.X
		if (xEdge >= xEndRec && xEdge >= xStartRec) || (xEdge <= xStartRec && xEdge <= xEndRec) {
			return false
		}
		yStartEdge := min(edge.A.Y, edge.B.Y)
		yEndEdge := max(edge.A.Y, edge.B.Y)
		if yStartEdge >= yStartRec && yStartEdge >= yEndRec {
			return false
		}
		if yEndEdge <= yStartRec && yEndEdge <= yEndRec {
			return false
		}
	}
	return true
}

func isHorizontal(edge Edge) bool {
	return edge.A.Y == edge.B.Y
}

func findArea(pointA, pointB Point) int {
	length := math.Abs(float64(pointA.X - pointB.X + 1))
	breadth := math.Abs(float64(pointA.Y - pointB.Y + 1))
	return int(length * breadth)
}

// var dpEdge map[Point]map[Point]bool
var dpPoint map[Point]bool

// func extractPointsAndCheck(poly []Point, pointA, pointB Point) bool {
// 	if _, ok := dpEdge[pointA]; ok {
// 		if len(dpEdge[pointA]) == 0 {
// 			dpEdge[pointA] = make(map[Point]bool)
// 		}
// 		if val, ok := dpEdge[pointA][pointB]; ok {
// 			return val
// 		}
// 	}
// 	if len(dpEdge[pointA]) == 0 {
// 		dpEdge[pointA] = make(map[Point]bool)
// 	}
// 	if pointA.X == pointB.X {
// 		for y := min(pointB.Y, pointA.Y); y <= max(pointB.Y, pointA.Y); y++ {
// 			point := Point{X: pointA.X, Y: y}
// 			if !pointInPolygon(poly, point) {
// 				dpEdge[pointA][pointB] = false
// 				return false
// 			}
// 		}
// 	} else {
// 		for x := min(pointB.X, pointA.X); x <= max(pointB.X, pointA.X); x++ {
// 			point := Point{X: x, Y: pointA.Y}
// 			if !pointInPolygon(poly, point) {
// 				dpEdge[pointA][pointB] = false
// 				return false
// 			}
// 		}
// 	}
// 	dpEdge[pointA][pointB] = true
// 	return true
// }

func pointInPolygon(poly []Point, p Point) bool {
	if val, ok := dpPoint[p]; ok {
		return val
	}
	n := len(poly)
	intersections := 0

	for i := 0; i < n; i++ {
		a := poly[i]
		b := poly[(i+1)%n]

		// Check if point lies exactly on the edge
		if onSegment(a, b, p) {
			dpPoint[p] = true
			return true
		}

		// Consider only vertical edges for ray casting
		if a.X == b.X {
			yMin := min(a.Y, b.Y)
			yMax := max(a.Y, b.Y)

			// Ray intersects vertical edge
			if p.Y >= yMin && p.Y < yMax && a.X > p.X {
				intersections++
			}
		}
	}

	dpPoint[p] = intersections%2 == 1
	return dpPoint[p]
}

func onSegment(a, b, p Point) bool {
	// Vertical edge
	if a.X == b.X && p.X == a.X {
		return p.Y >= min(a.Y, b.Y) && p.Y <= max(a.Y, b.Y)
	}
	// Horizontal edge
	if a.Y == b.Y && p.Y == a.Y {
		return p.X >= min(a.X, b.X) && p.X <= max(a.X, b.X)
	}
	return false
}

func min(nums ...int) int {
	res := nums[0]
	for _, num := range nums {
		if num < res {
			res = num
		}
	}
	return res
}

func max(nums ...int) int {
	res := nums[0]
	for _, num := range nums {
		if num > res {
			res = num
		}
	}
	return res
}
