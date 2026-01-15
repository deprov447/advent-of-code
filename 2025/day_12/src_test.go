package main

import (
	"fmt"
	"testing"
)

func TestRotateMatrix(t *testing.T) {
	input := []string{
		"123",
		"456",
		"789",
	}
	expectedOutput := []string{
		"741",
		"852",
		"963",
	}
	output := rotateMatrix(input)
	fmt.Println("input:  ", input)
	fmt.Println("output: ", output)
	fmt.Println("exout:  ", expectedOutput)
	for i := range output {
		if output[i] != expectedOutput[i] {
			t.Errorf("expected %s\n,gotouput %s", expectedOutput[i], output[i])
		}
	}
}

func TestOrientation(t *testing.T) {
	input := []string{
		"123",
		"456",
		"789",
	}
	/*
	   "789",
	   "456",
	   "123"
	*/
	expectedOutput := [][]string{
		{"123", "456", "789"},
		{"741", "852", "963"},
		{"987", "654", "321"},
		{"369", "258", "147"},
		{"321", "654", "987"},
		{"963", "852", "741"},
		{"789", "456", "123"},
		{"147", "258", "369"},
	}
	output := orientation(input)
	fmt.Println("input:  ", input)
	fmt.Println("output: ", output)
	fmt.Println("exout:  ", expectedOutput)
	if len(output) != len(expectedOutput) {
		t.Error("lens not equal")
	}
	match := func(or1, or2 []string) bool {
		for i := range or1 {
			if or1[i] != or2[i] {
				return false
			}
		}
		return true
	}
	for i := range output {
		found := false
		for j := range expectedOutput {
			if match(output[i], expectedOutput[j]) {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("couldnt find %s", output[i])
		}
	}
}

func TestCanFitDoFit(t *testing.T) {
	grid := [][]bool{
		{false, false, false, false},
		{false, false, false, false},
		{false, false, false, false},
		{false, false, false, false},
	}
	shape := []string{
		"..#",
		"..#",
		"###",
	}
	can, _ := canFitDoFit(grid, shape, 1, 2)
	if can {
		t.Error("can't fit")
	}

	can, _ = canFitDoFit(grid, shape, 3, 3)
	if can {
		t.Error("can't fit")
	}

	can, _ = canFitDoFit(grid, shape, 1, 1)
	if !can {
		t.Error("can fit")
	}

	fmt.Println(grid)
}
