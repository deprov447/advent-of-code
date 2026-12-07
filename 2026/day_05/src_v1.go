package main

import (
	"os"
	"strings"
	"strconv"
	"flag"
	"fmt"
	"slices"
	"maps"
) 

func postButtonPress (num int, button string) int {
	charPos1 := string(button[1])
	if charPos1 == "*" {
		multiplier, err := strconv.Atoi(button[2:len(button)-1])
		if err != nil {
			fmt.Println(err)
			return -1
		}
		return num*multiplier
	} else if charPos1 == "/" {
		divisor, err := strconv.Atoi(button[2:len(button)-1])
		if err != nil{
			fmt.Println(err)
			return -1
		}
		return num/divisor
		
	} else if charPos1 == "o" {
		res, err := strconv.Atoi(strconv.FormatInt(int64(num), 8))
		if err != nil {
			fmt.Println(err)
			return -1
		}
		return res 
	} else if charPos1 == "b" {
		if num <= 9 {
			return 0
		}
		numStr := strconv.Itoa(num)
		res, err := strconv.Atoi(numStr[:len(numStr)-1])
		if err != nil {
			fmt.Println(err)
			return -1
		}
		return res
	} else if strings.Contains(button, "->") {
		pos := strings.Index(button, "->")
		from := button[1:pos]
		to := button[pos+2:len(button)-1]
		res, err := strconv.Atoi(strings.ReplaceAll(strconv.Itoa(num), from, to))
		if err != nil {
			fmt.Println(err)
			return -1
		}
		return res;
	}
	buttonNum := button[1:len(button)-1]
	res, err := strconv.Atoi(strconv.Itoa(num) + buttonNum)
	if err != nil {
		fmt.Println(err)
		return -1
	}
	return res
}

func dfs (buttons []string,list []int, currentLevel, maxLevel int) []int {
	if currentLevel == maxLevel {
		return list
	}
	set := make(map[int]bool)
	for _, num := range list {
		for _, button := range buttons {
			resnum := postButtonPress(num, button)
			set[resnum] = true
		}
	}
	newlist := slices.Collect(maps.Keys(set))
	return dfs(buttons, newlist, currentLevel+1, maxLevel)
}

func main(){
	inputFilePath := flag.String("input", "./input.txt", "path of input file")
	flag.Parse()

	inp, _ := os.ReadFile(*inputFilePath)
	buttons := strings.Split(string(inp), " ")

	res:=0
	startingList := []int{0} 
	list := dfs(buttons,startingList, 0, 3)
	for _, num := range list {
		fmt.Println(num)
		res += num
	}
	fmt.Println(res)
}
