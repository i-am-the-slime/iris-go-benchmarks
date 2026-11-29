// Calendar scheduler: everyone's busy times for one working week are kept as sorted, merged
// intervals, and each meeting request is booked into the earliest slot when all attendees are
// free during working hours.
//
// Fairness: the PureScript keeps calendars in a Data.Map PersonId and rebuilds a calendar array
// on every booking (insertBy, then merging with unsnoc/snoc); the Go twin keeps calendars in a
// slice indexed by person and rebuilds each calendar into a fresh slice with the same
// insert-then-merge steps.
package main

import (
	"fmt"
	"slices"

	"holdout3/random"
)

const (
	peopleCount   = 2000
	minutesPerDay = 1440
)

type interval struct{ start, end int }

func workingHours(day int) interval {
	return interval{day*minutesPerDay + 9*60, day*minutesPerDay + 17*60}
}

func byStart(a, b interval) int { return a.start - b.start }

func mergeSorted(sorted []interval) []interval {
	var merged []interval
	for _, iv := range sorted {
		if n := len(merged); n > 0 && iv.start <= merged[n-1].end {
			merged[n-1].end = max(merged[n-1].end, iv.end)
		} else {
			merged = append(merged, iv)
		}
	}
	return merged
}

func addBusy(iv interval, calendar []interval) []interval {
	i, _ := slices.BinarySearchFunc(calendar, iv, byStart)
	return mergeSorted(slices.Insert(slices.Clone(calendar), i, iv))
}

func earliestFree(duration int, busy []interval) (int, bool) {
	for day := range 5 {
		window := workingHours(day)
		cursor := window.start
		found := false
		for _, iv := range busy {
			if iv.end <= window.start || iv.start >= window.end {
				continue
			}
			if iv.start-cursor >= duration {
				found = true
				break
			}
			cursor = max(cursor, iv.end)
		}
		if found || window.end-cursor >= duration {
			return cursor, true
		}
	}
	return 0, false
}

type request struct {
	attendees []int
	duration  int
}

func main() {
	requestCount := random.Size(400000)

	numbers := random.Ints(1066, peopleCount*12*3, 1000)
	calendars := make([][]interval, peopleCount)
	for person := range calendars {
		meetings := make([]interval, 12)
		for m := range meetings {
			at := (person*12 + m) * 3
			day := numbers[at] % 5
			begins := workingHours(day).start + numbers[at+1]%16*30
			meetings[m] = interval{begins, min(workingHours(day).end, begins+30*(1+numbers[at+2]%4))}
		}
		slices.SortStableFunc(meetings, byStart)
		calendars[person] = mergeSorted(meetings)
	}

	requestNumbers := random.Ints(1492, requestCount*6, 1000000)
	requests := make([]request, requestCount)
	for i := range requests {
		at := i * 6
		count := 2 + requestNumbers[at]%3
		var attendees []int
		for slot := 1; slot <= count; slot++ {
			p := requestNumbers[at+slot] % peopleCount
			if !slices.Contains(attendees, p) {
				attendees = append(attendees, p)
			}
		}
		requests[i] = request{attendees, 30 * (1 + requestNumbers[at+5]%3)}
	}

	booked, unbookable, bookedMinutes, checksum := 0, 0, 0, 0
	for _, r := range requests {
		var everyone []interval
		for _, p := range r.attendees {
			everyone = append(everyone, calendars[p]...)
		}
		slices.SortStableFunc(everyone, byStart)
		start, ok := earliestFree(r.duration, mergeSorted(everyone))
		if !ok {
			unbookable++
			continue
		}
		meeting := interval{start, start + r.duration}
		for _, p := range r.attendees {
			calendars[p] = addBusy(meeting, calendars[p])
		}
		booked++
		bookedMinutes += r.duration
		checksum = random.ChecksumStep(checksum, start%100000)
	}

	blocks, busyMinutes := 0, 0
	for _, c := range calendars {
		blocks += len(c)
		for _, iv := range c {
			busyMinutes += iv.end - iv.start
		}
	}
	fmt.Printf("requests: %d\n", requestCount)
	fmt.Printf("booked: %d\n", booked)
	fmt.Printf("unbookable: %d\n", unbookable)
	fmt.Printf("booked minutes: %d\n", bookedMinutes)
	fmt.Printf("busy blocks: %d\n", blocks)
	fmt.Printf("busy minutes: %d\n", busyMinutes)
	fmt.Printf("checksum: %d\n", checksum)
}
