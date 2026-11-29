// Encoding round trip: generated messages are run-length encoded, then base64 encoded, then both
// decoded and compared; every fiftieth base64 text is damaged on the way.
//
// Fairness: both sides hand-write base64. The PureScript splits arrays into chunks and looks
// letters up in a Data.Map Char Int; the Go twin walks byte slices in steps and uses a [256]int
// lookup table. The PureScript run-length decoder snocs pieces onto an array; the Go twin writes
// into a strings.Builder.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout3/random"
)

const alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

var sextetOf = func() [256]int {
	var table [256]int
	for i := range table {
		table[i] = -1
	}
	for i := 0; i < len(alphabet); i++ {
		table[alphabet[i]] = i
	}
	return table
}()

func runLengthEncode(text string) string {
	var b strings.Builder
	for i := 0; i < len(text); {
		j := i
		for j < len(text) && text[j] == text[i] {
			j++
		}
		b.WriteString(strconv.Itoa(j - i))
		b.WriteByte(text[i])
		i = j
	}
	return b.String()
}

func runLengthDecode(encoded string) (string, bool) {
	var b strings.Builder
	count := 0
	for i := 0; i < len(encoded); i++ {
		c := encoded[i]
		switch {
		case c >= '0' && c <= '9':
			count = count*10 + int(c-'0')
		case count == 0:
			return "", false
		default:
			b.WriteString(strings.Repeat(string(c), count))
			count = 0
		}
	}
	if count != 0 {
		return "", false
	}
	return b.String(), true
}

func base64Encode(bytes []byte) string {
	var b strings.Builder
	for start := 0; start < len(bytes); start += 3 {
		chunk := bytes[start:min(start+3, len(bytes))]
		group := 0
		for _, c := range chunk {
			group = group<<8 | int(c)
		}
		group <<= 8 * (3 - len(chunk))
		for i, shift := range []int{18, 12, 6, 0} {
			if i <= len(chunk) {
				b.WriteByte(alphabet[(group>>shift)&63])
			}
		}
		b.WriteString(strings.Repeat("=", 3-len(chunk)))
	}
	return b.String()
}

func base64Decode(text string) ([]byte, bool) {
	var out []byte
	for start := 0; start < len(text); start += 4 {
		chunk := text[start:min(start+4, len(text))]
		group, sextets := 0, 0
		for i := 0; i < len(chunk); i++ {
			if chunk[i] == '=' {
				continue
			}
			s := sextetOf[chunk[i]]
			if s < 0 {
				return nil, false
			}
			group = group<<6 | s
			sextets++
		}
		group <<= 6 * (4 - sextets)
		for i, shift := range []int{16, 8, 0} {
			if i < sextets-1 {
				out = append(out, byte((group>>shift)&255))
			}
		}
	}
	return out, true
}

func generateMessages(messageCount int) []string {
	numbers := random.Ints(6502, messageCount*81, 1000)
	letters := "abcdxyz"
	messages := make([]string, messageCount)
	for i := range messages {
		start := i * 81
		runCount := 5 + numbers[start]%36
		var b strings.Builder
		for run := range runCount {
			letter := letters[numbers[start+1+2*run]%7]
			b.WriteString(strings.Repeat(string(letter), 1+numbers[start+2+2*run]%12))
		}
		messages[i] = b.String()
	}
	return messages
}

func main() {
	messageCount := random.Size(120000)
	messages := generateMessages(messageCount)
	characters, runLengthCharacters, base64Characters := 0, 0, 0
	intact, damageDetected, mismatches, checksum := 0, 0, 0, 0
	for i, message := range messages {
		runLength := runLengthEncode(message)
		base64 := base64Encode([]byte(runLength))
		received := base64
		if i%50 == 49 {
			received = base64[:3] + "*" + base64[4:]
		}
		characters += len(message)
		runLengthCharacters += len(runLength)
		base64Characters += len(base64)
		for j := 0; j < len(base64); j++ {
			checksum = random.ChecksumStep(checksum, int(base64[j]))
		}
		bytes, ok := base64Decode(received)
		if !ok {
			damageDetected++
			continue
		}
		decoded, ok := runLengthDecode(string(bytes))
		switch {
		case !ok:
			damageDetected++
		case decoded == message:
			intact++
		default:
			mismatches++
		}
	}
	fmt.Printf("messages: %d\n", messageCount)
	fmt.Printf("characters: %d\n", characters)
	fmt.Printf("run-length characters: %d\n", runLengthCharacters)
	fmt.Printf("base64 characters: %d\n", base64Characters)
	fmt.Printf("intact: %d\n", intact)
	fmt.Printf("damage detected: %d\n", damageDetected)
	fmt.Printf("mismatches: %d\n", mismatches)
	fmt.Printf("checksum: %d\n", checksum)
}
