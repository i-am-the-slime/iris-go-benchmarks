package ffi

import (
	"os"
	"strconv"
)

func InputSize(fallback int) int {
	if len(os.Args) < 2 {
		return fallback
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil {
		return fallback
	}
	return n
}
