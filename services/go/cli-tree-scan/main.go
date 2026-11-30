// Walks a directory tree, keeps the files with the given extensions and at least a size, hashes
// their contents with SHA-256, and reports counts per extension, duplicates and the largest.
//
//	cli-tree-scan --root DIR [--ext .json,.md,.go] [--min-size 1024] [--top 15]
package main

import (
	"cmp"
	"crypto/sha256"
	"encoding/hex"
	"flag"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

type file struct {
	path string
	size int64
	hash string
}

func main() {
	root := flag.String("root", ".", "the tree")
	extensionList := flag.String("ext", ".json,.md,.go", "extensions to keep")
	minSize := flag.Int64("min-size", 1024, "smallest size to keep")
	top := flag.Int("top", 15, "how many of the largest to list")
	flag.Parse()
	extensions := strings.Split(*extensionList, ",")

	scanned, directories := 0, 0
	var kept []file
	err := filepath.WalkDir(*root, func(path string, entry fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if entry.IsDir() {
			if path != *root {
				directories++
			}
			return nil
		}
		scanned++
		if !slices.Contains(extensions, filepath.Ext(path)) {
			return nil
		}
		info, err := entry.Info()
		if err != nil {
			return err
		}
		if info.Size() < *minSize {
			return nil
		}
		content, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		sum := sha256.Sum256(content)
		relative, _ := filepath.Rel(*root, path)
		kept = append(kept, file{path: filepath.ToSlash(relative), size: info.Size(), hash: hex.EncodeToString(sum[:])})
		return nil
	})
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}

	totalBytes := int64(0)
	distinct := map[string]bool{}
	countByExtension := map[string]int{}
	bytesByExtension := map[string]int64{}
	for _, each := range kept {
		totalBytes += each.size
		distinct[each.hash] = true
		countByExtension[filepath.Ext(each.path)]++
		bytesByExtension[filepath.Ext(each.path)] += each.size
	}
	fmt.Printf("scanned %d files in %d directories\n", scanned, directories)
	fmt.Printf("matched %d files, %d bytes\n", len(kept), totalBytes)
	fmt.Printf("distinct contents %d, duplicated files %d\n", len(distinct), len(kept)-len(distinct))
	fmt.Println("by extension")
	for _, extension := range slices.Sorted(func(yield func(string) bool) {
		for extension := range countByExtension {
			if !yield(extension) {
				return
			}
		}
	}) {
		fmt.Printf("  %-6s %7d files %12d bytes\n", extension, countByExtension[extension], bytesByExtension[extension])
	}
	fmt.Println("largest")
	slices.SortFunc(kept, func(a, b file) int { return cmp.Or(cmp.Compare(b.size, a.size), strings.Compare(a.path, b.path)) })
	for _, each := range kept[:min(*top, len(kept))] {
		fmt.Printf("  %8d  %s  %s\n", each.size, each.hash[:12], each.path)
	}
}
