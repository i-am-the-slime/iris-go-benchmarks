package main

import (
	"fmt"

	"perceus/common"
)

func main() {
	n := common.Arg(4200000)
	var t *common.Node
	var checkpoints []*common.Node
	for i := n; i > 0; i-- {
		t = common.Insert(t, i, i%10 == 0)
		if i%5 == 0 {
			checkpoints = append(checkpoints, t)
		}
	}
	checkpoints = append(checkpoints, t)
	fmt.Println(common.CountTrue(checkpoints[len(checkpoints)-1]))
}
