package common

import (
	"os"
	"strconv"
)

// Arg returns the first command-line argument as an int, or fallback.
func Arg(fallback int) int {
	if len(os.Args) < 2 {
		return fallback
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil {
		return fallback
	}
	return n
}
