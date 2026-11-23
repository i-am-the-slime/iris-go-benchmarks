package common

type Color bool

const (
	Red   Color = false
	Black Color = true
)

// Node is an immutable red-black tree node; nil is a leaf.
type Node struct {
	color       Color
	left, right *Node
	key         int
	value       bool
}

func isRed(t *Node) bool { return t != nil && t.color == Red }

func Insert(t *Node, k int, v bool) *Node {
	if isRed(t) {
		r := ins(t, k, v)
		return &Node{Black, r.left, r.right, r.key, r.value}
	}
	return ins(t, k, v)
}

func ins(t *Node, kx int, vx bool) *Node {
	if t == nil {
		return &Node{color: Red, key: kx, value: vx}
	}
	if t.color == Red {
		switch {
		case kx < t.key:
			return &Node{Red, ins(t.left, kx, vx), t.right, t.key, t.value}
		case t.key < kx:
			return &Node{Red, t.left, ins(t.right, kx, vx), t.key, t.value}
		default:
			return &Node{Red, t.left, t.right, kx, vx}
		}
	}
	switch {
	case kx < t.key:
		if isRed(t.left) {
			return balanceLeft(ins(t.left, kx, vx), t.key, t.value, t.right)
		}
		return &Node{Black, ins(t.left, kx, vx), t.right, t.key, t.value}
	case t.key < kx:
		if isRed(t.right) {
			return balanceRight(t.left, t.key, t.value, ins(t.right, kx, vx))
		}
		return &Node{Black, t.left, ins(t.right, kx, vx), t.key, t.value}
	default:
		return &Node{Black, t.left, t.right, kx, vx}
	}
}

func balanceLeft(l *Node, k int, v bool, r *Node) *Node {
	switch {
	case isRed(l.left):
		ll := l.left
		return &Node{Red, &Node{Black, ll.left, ll.right, ll.key, ll.value}, &Node{Black, l.right, r, k, v}, l.key, l.value}
	case isRed(l.right):
		lr := l.right
		return &Node{Red, &Node{Black, l.left, lr.left, l.key, l.value}, &Node{Black, lr.right, r, k, v}, lr.key, lr.value}
	default:
		return &Node{Black, &Node{Red, l.left, l.right, l.key, l.value}, r, k, v}
	}
}

func balanceRight(l *Node, k int, v bool, r *Node) *Node {
	switch {
	case isRed(r.left):
		rl := r.left
		return &Node{Red, &Node{Black, l, rl.left, k, v}, &Node{Black, rl.right, r.right, r.key, r.value}, rl.key, rl.value}
	case isRed(r.right):
		rr := r.right
		return &Node{Red, &Node{Black, l, r.left, k, v}, &Node{Black, rr.left, rr.right, rr.key, rr.value}, r.key, r.value}
	default:
		return &Node{Black, l, &Node{Red, r.left, r.right, r.key, r.value}, k, v}
	}
}

// CountTrue folds the tree in order, counting true values.
func CountTrue(t *Node) int {
	count := 0
	for t != nil {
		count += CountTrue(t.left)
		if t.value {
			count++
		}
		t = t.right
	}
	return count
}
