// Todo reducer: an Elm-architecture to-do list where generated messages are applied to a model
// and the model is rendered into a checksummed summary every 250 messages.
//
// Fairness: the PureScript model is an immutable record holding a Data.Map; the Go twin mutates
// one Model through a pointer and keeps todos in a map[int]todo, so it never copies the model.
// Rendering sums over the todos, so map iteration order does not matter.
package main

import (
	"fmt"

	"holdout3/random"
)

type priority int

const (
	low priority = iota
	normal
	urgent
)

type visibility int

const (
	showAll visibility = iota
	showActive
	showCompleted
)

type todo struct {
	title     string
	done      bool
	createdAt int
	priority  priority
}

type model struct {
	todos      map[int]todo
	nextID     int
	visibility visibility
	clock      int
	renamed    int
	cleared    int
}

type msgKind int

const (
	addTodo msgKind = iota
	toggle
	remove
	rename
	setVisibility
	clearCompleted
	toggleAll
	bumpPriority
	tick
)

type msg struct {
	kind       msgKind
	id         int
	title      string
	priority   priority
	visibility visibility
}

func main() {
	messageCount := random.Size(800000)
	messages := generateMessages(messageCount)
	m := &model{todos: map[int]todo{}}
	checksum, renders := 0, 0
	for i, message := range messages {
		m.update(message)
		if i%250 == 0 {
			checksum = m.view().checksum(checksum)
			renders++
		}
	}
	done := 0
	for _, t := range m.todos {
		if t.done {
			done++
		}
	}
	fmt.Printf("messages: %d\n", messageCount)
	fmt.Printf("todos: %d\n", len(m.todos))
	fmt.Printf("done: %d\n", done)
	fmt.Printf("next id: %d\n", m.nextID)
	fmt.Printf("clock: %d\n", m.clock)
	fmt.Printf("renamed: %d\n", m.renamed)
	fmt.Printf("cleared: %d\n", m.cleared)
	fmt.Printf("renders: %d\n", renders)
	fmt.Printf("checksum: %d\n", checksum)
}

func (m *model) update(message msg) {
	switch message.kind {
	case addTodo:
		m.todos[m.nextID] = todo{title: message.title, createdAt: m.clock, priority: message.priority}
		m.nextID++
	case toggle:
		if t, ok := m.todos[message.id]; ok {
			t.done = !t.done
			m.todos[message.id] = t
		}
	case remove:
		delete(m.todos, message.id)
	case rename:
		if t, ok := m.todos[message.id]; ok {
			t.title = message.title
			m.todos[message.id] = t
			m.renamed++
		}
	case setVisibility:
		m.visibility = message.visibility
	case clearCompleted:
		for id, t := range m.todos {
			if t.done {
				delete(m.todos, id)
				m.cleared++
			}
		}
	case toggleAll:
		everythingDone := true
		for _, t := range m.todos {
			if !t.done {
				everythingDone = false
				break
			}
		}
		for id, t := range m.todos {
			t.done = !everythingDone
			m.todos[id] = t
		}
	case bumpPriority:
		if t, ok := m.todos[message.id]; ok {
			if t.priority == low {
				t.priority = normal
			} else {
				t.priority = urgent
			}
			m.todos[message.id] = t
		}
	case tick:
		m.clock++
	}
}

type viewSummary struct {
	visibleCount, urgentVisible, titleLetters, oldestAge int
}

func (m *model) view() viewSummary {
	var s viewSummary
	for _, t := range m.todos {
		switch {
		case m.visibility == showActive && t.done, m.visibility == showCompleted && !t.done:
			continue
		}
		s.visibleCount++
		if t.priority == urgent {
			s.urgentVisible++
		}
		s.titleLetters += len(t.title)
		s.oldestAge = max(s.oldestAge, m.clock-t.createdAt)
	}
	return s
}

func (s viewSummary) checksum(checksum int) int {
	for _, v := range []int{s.visibleCount, s.urgentVisible, s.titleLetters, s.oldestAge} {
		checksum = random.ChecksumStep(checksum, v)
	}
	return checksum
}

var titleWords = []string{"buy", "milk", "call", "mum", "fix", "bike", "write", "report", "water", "plants", "book", "flights", "pay", "rent", "clean", "garage"}

func titleFrom(detail int) string {
	return titleWords[detail%16] + " " + titleWords[(detail/16)%16]
}

// generateMessages turns two random numbers into each message: one picks the kind, one the details.
func generateMessages(messageCount int) []msg {
	numbers := random.Ints(777, 2*messageCount, 1000000)
	messages := make([]msg, messageCount)
	for i := range messages {
		kind := numbers[2*i] % 1000
		detail := numbers[2*i+1]
		someTodo := max(0, i*3/10-detail%2000)
		var m msg
		switch {
		case kind < 300:
			m = msg{kind: addTodo, title: titleFrom(detail), priority: priority(detail % 3)}
		case kind < 500:
			m = msg{kind: toggle, id: someTodo}
		case kind < 600:
			m = msg{kind: remove, id: someTodo}
		case kind < 700:
			m = msg{kind: rename, id: someTodo, title: titleFrom(detail / 7)}
		case kind < 750:
			m = msg{kind: setVisibility, visibility: visibility(detail % 3)}
		case kind < 753:
			m = msg{kind: clearCompleted}
		case kind < 754 && detail%50 == 0:
			m = msg{kind: toggleAll}
		case kind < 880:
			m = msg{kind: bumpPriority, id: someTodo}
		default:
			m = msg{kind: tick}
		}
		messages[i] = m
	}
	return messages
}
