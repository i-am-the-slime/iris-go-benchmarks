// 1869. Longer Contiguous Segments of Ones than Zeros — one pass.
package main

import (
	"encoding/json"
	"fmt"

	"leetcode/random"
)

func checkZeroOnes(s string) bool {
	longestOnes, longestZeros, run := 0, 0, 0
	for i := 0; i < len(s); i++ {
		if i > 0 && s[i] == s[i-1] {
			run++
		} else {
			run = 1
		}
		if s[i] == '1' {
			longestOnes = max(longestOnes, run)
		} else {
			longestZeros = max(longestZeros, run)
		}
	}
	return longestOnes > longestZeros
}

func randomBits(seed int) string {
	draws := random.Ints(uint32(seed), 50000, 100)
	bits := make([]byte, len(draws))
	for i, d := range draws {
		if d < 40+seed%21 {
			bits[i] = '1'
		} else {
			bits[i] = '0'
		}
	}
	return string(bits)
}

func main() {
	printLikePureScript([]bool{checkZeroOnes("1101"), checkZeroOnes("111000"), checkZeroOnes("110100010")})
	cases := random.Size(2000)
	checksum := 0
	for c := 1; c <= cases; c++ {
		answer := 0
		if checkZeroOnes(randomBits(c)) {
			answer = 1
		}
		checksum = random.ChecksumStep(checksum, answer)
	}
	fmt.Println(checksum)
}

// printLikePureScript prints a sample answer the way PureScript's show does: [2,4,3], not [2 4 3].
func printLikePureScript(answer any) {
	shown, _ := json.Marshal(answer)
	fmt.Println(string(shown))
}
