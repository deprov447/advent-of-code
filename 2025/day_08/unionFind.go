package main

type UnionFind struct {
	rank          []int
	parent        []int
	numComponents int
}

func (u *UnionFind) Init(nodes int) {
	u.rank = make([]int, nodes)
	u.parent = make([]int, nodes)
	for i := range nodes {
		u.parent[i] = i
	}
	u.numComponents = nodes
}

func (u *UnionFind) FindParent(i int) int {
	if i == u.parent[i] {
		return i
	}
	u.parent[i] = u.FindParent(u.parent[i])
	return u.parent[i]
}

func (u *UnionFind) Union(i int, j int) {
	parentI := u.FindParent(i)
	parentJ := u.FindParent(j)

	if parentI == parentJ {
		return
	}

	u.numComponents--
	if u.rank[parentI] < u.rank[parentJ] {
		u.parent[parentI] = parentJ
	} else if u.rank[parentI] > u.rank[parentJ] {
		u.parent[parentJ] = parentI
	} else {
		u.parent[parentJ] = parentI
		u.rank[parentI]++
	}
}
