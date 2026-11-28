// A diff of two DNA sequences: the longest common subsequence by dynamic programming over the
// whole table, then walked back from the corner into an edit script of kept, deleted and
// inserted letters.
package main

import (
	"fmt"
	"slices"

	"holdout/random"
)

type editKind int

const (
	keep editKind = iota
	remove
	insert
)

type edit struct {
	kind   editKind
	letter byte
}

// diff prefers deleting from the old sequence over inserting from the new one when both keep
// the common subsequence as long.
func diff(old, new []byte) []edit {
	table := make([][]int, len(old)+1)
	for i := range table {
		table[i] = make([]int, len(new)+1)
	}
	for i := 1; i <= len(old); i++ {
		for j := 1; j <= len(new); j++ {
			if old[i-1] == new[j-1] {
				table[i][j] = table[i-1][j-1] + 1
			} else {
				table[i][j] = max(table[i-1][j], table[i][j-1])
			}
		}
	}
	var edits []edit
	i, j := len(old), len(new)
	for i > 0 || j > 0 {
		switch {
		case i > 0 && j > 0 && old[i-1] == new[j-1]:
			edits = append(edits, edit{keep, old[i-1]})
			i, j = i-1, j-1
		case i > 0 && (j == 0 || table[i-1][j] >= table[i][j-1]):
			edits = append(edits, edit{remove, old[i-1]})
			i--
		default:
			edits = append(edits, edit{insert, new[j-1]})
			j--
		}
	}
	slices.Reverse(edits)
	return edits
}

// hunkCount counts the stretches of deletions and insertions between kept letters.
func hunkCount(edits []edit) int {
	hunks := 0
	previous := keep
	for _, e := range edits {
		if previous == keep && e.kind != keep {
			hunks++
		}
		previous = e.kind
	}
	return hunks
}

const bases = "ACGT"

// randomPair returns two thousand bases and a copy in which about three bases in twenty are
// deleted, changed, or have another inserted before them.
func randomPair(seed int) (old, new []byte) {
	s := random.NewStream(seed)
	old = make([]byte, 2000)
	for i := range old {
		old[i] = bases[s.Below(4)]
	}
	for _, letter := range old {
		kind := s.Below(20)
		base := bases[s.Below(4)]
		switch kind {
		case 0:
		case 1:
			new = append(new, base)
		case 2:
			new = append(new, base, letter)
		default:
			new = append(new, letter)
		}
	}
	return old, new
}

func main() {
	pairCount := random.Size(30)
	common, hunks, checksum := 0, 0, 0
	for n := 1; n <= pairCount; n++ {
		edits := diff(randomPair(n))
		hunks += hunkCount(edits)
		for _, e := range edits {
			if e.kind == keep {
				common++
				checksum = random.ChecksumStep(checksum, int(e.letter))
			}
		}
	}
	fmt.Printf("pairs %d, common letters %d, hunks %d\n", pairCount, common, hunks)
	fmt.Println("checksum", checksum)
}
