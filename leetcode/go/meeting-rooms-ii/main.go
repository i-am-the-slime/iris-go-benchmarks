// 253. Meeting Rooms II — sweep sorted start times against sorted end times.
package main

import (
	"fmt"
	"slices"

	"leetcode/random"
)

func minMeetingRooms(intervals [][2]int) int {
	starts := make([]int, len(intervals))
	ends := make([]int, len(intervals))
	for i, iv := range intervals {
		starts[i], ends[i] = iv[0], iv[1]
	}
	slices.Sort(starts)
	slices.Sort(ends)
	rooms, e := 0, 0
	for _, s := range starts {
		if s < ends[e] {
			rooms++
		} else {
			e++
		}
	}
	return rooms
}

func randomMeetings(seed int) [][2]int {
	starts := random.Ints(uint32(seed), 200000, 10000000)
	durations := random.Ints(uint32(seed+1000), 200000, 10000)
	meetings := make([][2]int, len(starts))
	for i := range meetings {
		meetings[i] = [2]int{starts[i], starts[i] + 1 + durations[i]}
	}
	return meetings
}

func main() {
	cases := random.Size(20)
	checksum := 0
	for c := 1; c <= cases; c++ {
		checksum = random.ChecksumStep(checksum, minMeetingRooms(randomMeetings(c)))
	}
	fmt.Println(checksum)
}
