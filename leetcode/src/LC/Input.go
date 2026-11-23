package ffi

import (
	"os"
	"strconv"
)

func InputSize(fallback int32) int32 {
	if len(os.Args) < 2 {
		return fallback
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil {
		return fallback
	}
	return int32(n)
}
