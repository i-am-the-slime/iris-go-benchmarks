// Runs `echo line N` many times, one after the other, and reports what came back.
//
//	cli-exec [--count 500]
package main

import (
	"flag"
	"fmt"
	"os"
	"os/exec"
	"strconv"
	"strings"
)

func main() {
	count := flag.Int("count", 500, "how many times to run echo")
	flag.Parse()
	var outputs []string
	for number := 1; number <= *count; number++ {
		output, err := exec.Command("echo", "line", strconv.Itoa(number)).Output()
		if err != nil {
			fmt.Fprintln(os.Stderr, err)
			os.Exit(1)
		}
		outputs = append(outputs, strings.TrimSpace(string(output)))
	}
	total := 0
	for _, output := range outputs {
		total += len(output)
	}
	fmt.Printf("ran %d commands, %d bytes of output\n", len(outputs), total)
	fmt.Printf("first %q, last %q\n", outputs[0], outputs[len(outputs)-1])
}
