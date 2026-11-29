// Image filter: two 3x3 box blurs and a Sobel edge detector over a generated greyscale picture,
// then a count of strong edges and a 16-band histogram.
//
// Fairness: both sides walk small kernel slices of {dx, dy, weight}; the PureScript builds each
// stage with Array.mapWithIndex and counts the histogram with one filter per band, while the Go
// twin fills a preallocated slice and counts the histogram in a single pass.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout3/random"
)

type image struct {
	width, height int
	pixels        []int
}

type weight struct{ dx, dy, weight int }

func (img *image) at(x, y int) int {
	x = min(max(x, 0), img.width-1)
	y = min(max(y, 0), img.height-1)
	return img.pixels[y*img.width+x]
}

func (img *image) weighted(kernel []weight, x, y int) int {
	total := 0
	for _, k := range kernel {
		total += k.weight * img.at(x+k.dx, y+k.dy)
	}
	return total
}

func (img *image) convolve(pixel func(img *image, x, y int) int) *image {
	out := &image{img.width, img.height, make([]int, len(img.pixels))}
	for i := range out.pixels {
		out.pixels[i] = pixel(img, i%img.width, i/img.width)
	}
	return out
}

var boxKernel = func() []weight {
	var k []weight
	for dy := -1; dy <= 1; dy++ {
		for dx := -1; dx <= 1; dx++ {
			k = append(k, weight{dx, dy, 1})
		}
	}
	return k
}()

var horizontal = []weight{
	{-1, -1, -1}, {1, -1, 1},
	{-1, 0, -2}, {1, 0, 2},
	{-1, 1, -1}, {1, 1, 1},
}

var vertical = []weight{
	{-1, -1, -1}, {0, -1, -2}, {1, -1, -1},
	{-1, 1, 1}, {0, 1, 2}, {1, 1, 1},
}

func abs(x int) int {
	if x < 0 {
		return -x
	}
	return x
}

func boxBlur(img *image) *image {
	return img.convolve(func(img *image, x, y int) int { return img.weighted(boxKernel, x, y) / 9 })
}

func sobel(img *image) *image {
	return img.convolve(func(img *image, x, y int) int {
		return min(255, abs(img.weighted(horizontal, x, y))+abs(img.weighted(vertical, x, y)))
	})
}

func main() {
	side := random.Size(2600)
	noise := random.Ints(99, side*side, 48)
	picture := &image{side, side, make([]int, side*side)}
	for i, grain := range noise {
		x, y := i%side, i/side
		picture.pixels[i] = ((x*7+y*13)%256 + grain) % 256
	}
	edges := sobel(boxBlur(boxBlur(picture)))

	strong, brightness, checksum := 0, 0, 0
	var histogram [16]int
	for _, p := range edges.pixels {
		if p > 64 {
			strong++
		}
		histogram[p/16]++
		brightness += p
		checksum = random.ChecksumStep(checksum, p)
	}
	bands := make([]string, len(histogram))
	for i, count := range histogram {
		bands[i] = strconv.Itoa(count)
	}
	fmt.Printf("pixels: %d\n", len(edges.pixels))
	fmt.Printf("strong edges: %d\n", strong)
	fmt.Printf("histogram: [%s]\n", strings.Join(bands, ","))
	fmt.Printf("brightness: %d\n", brightness)
	fmt.Printf("checksum: %d\n", checksum)
}
