// K-means: Lloyd's iterations over generated 2D points until no point changes cluster.
//
// Fairness: the PureScript recomputes each centroid by filtering the zipped points, k passes per
// iteration, and allocates new arrays each round; the Go twin does the same k filtering passes,
// appending each cluster to a fresh slice. Go may fuse multiply-adds on arm64; outputs are rounded.
package main

import (
	"fmt"
	"math"
	"slices"
	"strconv"
	"strings"

	"holdout3/random"
)

const clusterCount = 8

type point struct{ x, y float64 }

func squaredDistance(a, b point) float64 {
	dx := a.x - b.x
	dy := a.y - b.y
	return dx*dx + dy*dy
}

func nearest(centroids []point, p point) int {
	best, bestDistance := 0, 1.0e300
	for i, c := range centroids {
		if d := squaredDistance(p, c); d < bestDistance {
			best, bestDistance = i, d
		}
	}
	return best
}

func assign(centroids, points []point) []int {
	out := make([]int, len(points))
	for i, p := range points {
		out[i] = nearest(centroids, p)
	}
	return out
}

func meanOfCluster(points []point, assignments []int, index int, previous point) point {
	var members []point
	for i, p := range points {
		if assignments[i] == index {
			members = append(members, p)
		}
	}
	if len(members) == 0 {
		return previous
	}
	var total point
	for _, p := range members {
		total.x += p.x
		total.y += p.y
	}
	count := float64(len(members))
	return point{total.x / count, total.y / count}
}

func cluster(budget int, points, centroids []point) ([]point, []int, int) {
	assignments := assign(centroids, points)
	for iteration := 1; ; iteration++ {
		moved := make([]point, len(centroids))
		for i, c := range centroids {
			moved[i] = meanOfCluster(points, assignments, i, c)
		}
		reassigned := assign(moved, points)
		if slices.Equal(reassigned, assignments) || iteration >= budget {
			return moved, reassigned, iteration
		}
		centroids, assignments = moved, reassigned
	}
}

func main() {
	pointCount := random.Size(500000)
	numbers := random.Ints(2718, 3*pointCount, 2001)
	points := make([]point, pointCount)
	for i := range points {
		angle := float64(numbers[3*i]%clusterCount) * 0.785
		centre := point{60.0 * math.Cos(angle), 60.0 * math.Sin(angle)}
		points[i] = point{
			centre.x + float64(numbers[3*i+1]-1000)/100.0,
			centre.y + float64(numbers[3*i+2]-1000)/100.0,
		}
	}

	centroids, assignments, iterations := cluster(60, points, slices.Clone(points[:clusterCount]))

	sizes := make([]string, clusterCount)
	for c := range clusterCount {
		n := 0
		for _, a := range assignments {
			if a == c {
				n++
			}
		}
		sizes[c] = strconv.Itoa(n)
	}
	inertia := 0.0
	for i, p := range points {
		inertia += squaredDistance(p, centroids[assignments[i]])
	}
	fingerprint := 0.0
	for _, c := range centroids {
		fingerprint += c.x + 3.0*c.y
	}
	fmt.Printf("points: %d\n", pointCount)
	fmt.Printf("iterations: %d\n", iterations)
	fmt.Printf("cluster sizes: [%s]\n", strings.Join(sizes, ","))
	fmt.Printf("inertia: %d\n", int(math.Round(inertia)))
	fmt.Printf("centroid fingerprint: %d\n", int(math.Round(fingerprint*1000.0)))
}
