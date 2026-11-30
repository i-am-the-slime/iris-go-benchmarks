// A CLI with nearly nothing to do, for start-up time and binary size.
//
//	cli-startup --version | greet --name Ada | sum 1 2 3
package main

import (
	"flag"
	"fmt"
	"os"
	"strconv"
)

func main() {
	if len(os.Args) < 2 {
		usage()
	}
	switch os.Args[1] {
	case "--version":
		fmt.Println("svc 1.4.2")
	case "greet":
		flags := flag.NewFlagSet("greet", flag.ExitOnError)
		name := flags.String("name", "stranger", "who to greet")
		flags.Parse(os.Args[2:])
		fmt.Printf("Hello, %s!\n", *name)
	case "sum":
		total := 0
		for _, argument := range os.Args[2:] {
			number, err := strconv.Atoi(argument)
			if err != nil {
				fmt.Fprintf(os.Stderr, "not a number: %s\n", argument)
				os.Exit(2)
			}
			total += number
		}
		fmt.Println(total)
	default:
		usage()
	}
}

func usage() {
	fmt.Fprintln(os.Stderr, "usage: cli-startup --version | greet --name NAME | sum N...")
	os.Exit(2)
}
