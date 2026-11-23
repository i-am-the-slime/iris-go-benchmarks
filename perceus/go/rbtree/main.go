package main

import (
	"fmt"

	"perceus/common"
)

func main() {
	n := common.Arg(4200000)
	var t *common.Node
	for i := n; i > 0; i-- {
		t = common.Insert(t, i, i%10 == 0)
	}
	fmt.Println(common.CountTrue(t))
}
