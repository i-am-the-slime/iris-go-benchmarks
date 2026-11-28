// A sweep line across many random rectangles, left to right: the area they cover together, and
// how many pairs of them overlap. The rectangles the line crosses are kept ordered by their
// bottom edge, so the covered height is one pass over them.
package main

import (
	"cmp"
	"fmt"
	"slices"

	"holdout2/random"
)

type rectangle struct{ id, left, right, bottom, top int }

// crossing is a rectangle the line crosses.
type crossing struct{ bottom, top, id int }

func compareCrossings(a, b crossing) int {
	return cmp.Or(cmp.Compare(a.bottom, b.bottom), cmp.Compare(a.top, b.top), cmp.Compare(a.id, b.id))
}

// event is where the line meets a rectangle's left or right edge. Right edges sort first, so
// that rectangles that only touch don't overlap.
type event struct {
	x     int
	opens bool
	r     rectangle
}

func boolOrder(b bool) int {
	if b {
		return 1
	}
	return 0
}

// coveredHeight is the total height of the union of the crossings, which come ordered by
// their bottom.
func coveredHeight(active []crossing) int {
	height, reach := 0, 0
	for _, c := range active {
		if c.top > reach {
			height += c.top - max(c.bottom, reach)
			reach = c.top
		}
	}
	return height
}

func main() {
	count := random.Size(80000)
	xs := random.Ints(21, count, 20000)
	ys := random.Ints(22, count, 20000)
	widths := random.Ints(23, count, 400)
	heights := random.Ints(24, count, 400)
	events := make([]event, 0, 2*count)
	for i := range count {
		r := rectangle{i, xs[i], xs[i] + widths[i] + 1, ys[i], ys[i] + heights[i] + 1}
		events = append(events, event{r.left, true, r}, event{r.right, false, r})
	}
	slices.SortFunc(events, func(a, b event) int {
		return cmp.Or(cmp.Compare(a.x, b.x), cmp.Compare(boolOrder(a.opens), boolOrder(b.opens)), cmp.Compare(a.r.id, b.r.id))
	})

	var active []crossing
	lastX, area, overlaps, mostActive := 0, 0, 0, 0
	for _, e := range events {
		if e.x != lastX {
			area += coveredHeight(active) * (e.x - lastX)
			lastX = e.x
		}
		c := crossing{e.r.bottom, e.r.top, e.r.id}
		at, _ := slices.BinarySearchFunc(active, c, compareCrossings)
		if e.opens {
			for _, other := range active {
				if other.bottom < c.top && c.bottom < other.top {
					overlaps++
				}
			}
			active = slices.Insert(active, at, c)
			mostActive = max(mostActive, len(active))
		} else {
			active = slices.Delete(active, at, at+1)
		}
	}

	fmt.Printf("rectangles %d\n", count)
	fmt.Printf("covered area %d\n", area)
	fmt.Printf("overlapping pairs %d\n", overlaps)
	fmt.Printf("most crossed at once %d\n", mostActive)
}
