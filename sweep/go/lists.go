package main

// intList is a singly linked list, the shape of a PureScript List, so the list
// sections compare a list with a list rather than with a slice.
type intList struct {
	head int
	tail *intList
}

func listOf(xs []int) *intList {
	var list *intList
	for i := len(xs) - 1; i >= 0; i-- {
		list = &intList{xs[i], list}
	}
	return list
}

func (list *intList) slice() []int {
	var xs []int
	for ; list != nil; list = list.tail {
		xs = append(xs, list.head)
	}
	return xs
}

func consReverse(xs []int) *intList {
	var consed *intList
	for _, x := range xs {
		consed = &intList{x, consed}
	}
	var reversed *intList
	for ; consed != nil; consed = consed.tail {
		reversed = &intList{consed.head, reversed}
	}
	return reversed
}

func sumListLoop(list *intList) int {
	total := 0
	for ; list != nil; list = list.tail {
		total += list.head
	}
	return total
}

func doubleList(list *intList) *intList {
	var head *intList
	tail := &head
	for ; list != nil; list = list.tail {
		cell := &intList{head: list.head * 2}
		*tail = cell
		tail = &cell.tail
	}
	return head
}

func sumListRecursive(list *intList) int {
	if list == nil {
		return 0
	}
	return list.head + sumListRecursive(list.tail)
}

func listDigest(list *intList) int { return digestInts(list.slice()) }
