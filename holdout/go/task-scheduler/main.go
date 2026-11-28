// A build scheduler: tasks with durations and dependencies on each other, run by a pool of
// workers that always pick the lowest numbered task whose dependencies are done. With a single
// worker that is a topological sort; the critical path follows from it.
package main

import (
	"cmp"
	"container/heap"
	"fmt"
	"slices"

	"holdout/random"
)

type project struct {
	durations    []int
	dependencies [][]int
	dependents   [][]int
}

type completion struct{ task, finish int }

type taskHeap []int

func (h taskHeap) Len() int           { return len(h) }
func (h taskHeap) Less(i, j int) bool { return h[i] < h[j] }
func (h taskHeap) Swap(i, j int)      { h[i], h[j] = h[j], h[i] }
func (h *taskHeap) Push(x any)        { *h = append(*h, x.(int)) }
func (h *taskHeap) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

type eventHeap []completion

func (h eventHeap) Len() int { return len(h) }
func (h eventHeap) Less(i, j int) bool {
	if h[i].finish != h[j].finish {
		return h[i].finish < h[j].finish
	}
	return h[i].task < h[j].task
}
func (h eventHeap) Swap(i, j int) { h[i], h[j] = h[j], h[i] }
func (h *eventHeap) Push(x any)   { *h = append(*h, x.(completion)) }
func (h *eventHeap) Pop() any {
	old := *h
	x := old[len(old)-1]
	*h = old[:len(old)-1]
	return x
}

// schedule returns every task in the order it is finished, and when.
func schedule(workers int, p project) []completion {
	waitingOn := make([]int, len(p.durations))
	ready := &taskHeap{}
	for task, needs := range p.dependencies {
		waitingOn[task] = len(needs)
		if len(needs) == 0 {
			*ready = append(*ready, task)
		}
	}
	heap.Init(ready)
	running := &eventHeap{}
	time := 0
	var completions []completion
	for {
		for ready.Len() > 0 && running.Len() < workers {
			task := heap.Pop(ready).(int)
			heap.Push(running, completion{task, time + p.durations[task]})
		}
		if running.Len() == 0 {
			return completions
		}
		done := heap.Pop(running).(completion)
		time = done.finish
		completions = append(completions, done)
		for _, dependent := range p.dependents[done.task] {
			waitingOn[dependent]--
			if waitingOn[dependent] == 0 {
				heap.Push(ready, dependent)
			}
		}
	}
}

// criticalPath is how long the project takes with as many workers as tasks: the longest chain
// of durations, found by going through the tasks in a topological order.
func criticalPath(p project, order []completion) int {
	finish := make([]int, len(p.durations))
	longest := 0
	for _, c := range order {
		start := 0
		for _, need := range p.dependencies[c.task] {
			start = max(start, finish[need])
		}
		finish[c.task] = start + p.durations[c.task]
		longest = max(longest, finish[c.task])
	}
	return longest
}

// randomProject shuffles the tasks into a hidden order and lets each depend on up to three of
// the forty before it in that order, which keeps the dependencies free of cycles.
func randomProject(taskCount int) project {
	durations := random.Ints(41, taskCount, 60)
	for i := range durations {
		durations[i]++
	}
	keys := random.Ints(42, taskCount, 1000000000)
	hiddenOrder := make([]int, taskCount)
	for i := range hiddenOrder {
		hiddenOrder[i] = i
	}
	slices.SortFunc(hiddenOrder, func(a, b int) int {
		return cmp.Or(cmp.Compare(keys[a], keys[b]), cmp.Compare(a, b))
	})
	dependencies := make([][]int, taskCount)
	dependents := make([][]int, taskCount)
	s := random.NewStream(43)
	for position := 1; position < taskCount; position++ {
		task := hiddenOrder[position]
		count := s.Below(4)
		for range count {
			need := hiddenOrder[position-1-s.Below(min(position, 40))]
			if !slices.Contains(dependencies[task], need) {
				dependencies[task] = append(dependencies[task], need)
				dependents[need] = append(dependents[need], task)
			}
		}
	}
	return project{durations, dependencies, dependents}
}

func orderChecksum(completions []completion) int {
	checksum := 0
	for _, c := range completions {
		checksum = random.ChecksumStep(checksum, c.task)
	}
	return checksum
}

func main() {
	taskCount := random.Size(200000)
	p := randomProject(taskCount)
	alone := schedule(1, p)
	team := schedule(8, p)
	fmt.Printf("tasks %d, critical path %d\n", taskCount, criticalPath(p, alone))
	fmt.Printf("one worker: done at %d, order checksum %d\n", alone[len(alone)-1].finish, orderChecksum(alone))
	fmt.Printf("eight workers: done at %d, order checksum %d\n", team[len(team)-1].finish, orderChecksum(team))
}
