// Bank ledger: validated account events, rejected ones tallied by reason, periodic interest.
package main

import (
	"errors"
	"fmt"
	"sort"

	"holdout4/random"
)

const accountCount = 6000

type status int

const (
	active status = iota
	frozen
	closed
)

type account struct {
	balance  int
	status   status
	postings int
}

var (
	errNoSuchAccount = errors.New("no such account")
	errAlreadyOpen   = errors.New("already open")
	errFrozen        = errors.New("frozen")
	errClosed        = errors.New("closed")
	errInvalidAmount = errors.New("invalid amount")
	errSameAccount   = errors.New("same account")
)

type insufficientFunds struct{ needed, available int }

func (insufficientFunds) Error() string { return "insufficient funds" }

type ledger struct {
	accounts                                    map[int]*account
	deposited, withdrawn, transferred, interest int
	rejected                                    map[string]int
	shortfall                                   int
}

func (l *ledger) active(id int) (*account, error) {
	a, ok := l.accounts[id]
	if !ok {
		return nil, errNoSuchAccount
	}
	switch a.status {
	case frozen:
		return nil, errFrozen
	case closed:
		return nil, errClosed
	}
	return a, nil
}

func (l *ledger) deposit(id, amount int) error {
	if amount <= 0 {
		return errInvalidAmount
	}
	a, err := l.active(id)
	if err != nil {
		return err
	}
	a.balance += amount
	a.postings++
	l.deposited += amount
	return nil
}

func (l *ledger) withdraw(id, amount int) error {
	if amount <= 0 {
		return errInvalidAmount
	}
	a, err := l.active(id)
	if err != nil {
		return err
	}
	if a.balance < amount {
		return insufficientFunds{amount, a.balance}
	}
	a.balance -= amount
	a.postings++
	l.withdrawn += amount
	return nil
}

func (l *ledger) transfer(from, to, amount int) error {
	if amount <= 0 {
		return errInvalidAmount
	}
	if from == to {
		return errSameAccount
	}
	source, err := l.active(from)
	if err != nil {
		return err
	}
	target, err := l.active(to)
	if err != nil {
		return err
	}
	if source.balance < amount {
		return insufficientFunds{amount, source.balance}
	}
	source.balance -= amount
	source.postings++
	target.balance += amount
	target.postings++
	l.transferred += amount
	return nil
}

func (l *ledger) apply(kind, a, b, amount int) error {
	switch {
	case kind < 4:
		if acc, ok := l.accounts[a]; ok {
			if acc.status != closed {
				return errAlreadyOpen
			}
			acc.status = active
			return nil
		}
		l.accounts[a] = &account{}
	case kind < 34:
		return l.deposit(a, amount)
	case kind < 59:
		return l.withdraw(a, amount)
	case kind < 94:
		return l.transfer(a, b, amount)
	case kind < 96:
		acc, err := l.active(a)
		if err != nil {
			return err
		}
		acc.status = frozen
	case kind < 99:
		acc, ok := l.accounts[a]
		if !ok {
			return errNoSuchAccount
		}
		switch acc.status {
		case frozen:
			acc.status = active
		case closed:
			return errClosed
		}
	default:
		acc, err := l.active(a)
		if err != nil {
			return err
		}
		l.withdrawn += acc.balance
		acc.balance = 0
		acc.status = closed
		acc.postings++
	}
	return nil
}

func (l *ledger) creditInterest() {
	for _, a := range l.accounts {
		if a.status == active && a.balance >= 100 {
			paid := a.balance / 100
			a.balance += paid
			l.interest += paid
		}
	}
}

func main() {
	eventCount := random.Size(4000000)
	l := &ledger{accounts: map[int]*account{}, rejected: map[string]int{}}
	for index, row := range random.Rows(2024, eventCount, 4, 1000000) {
		if index%50000 == 49999 {
			l.creditInterest()
			continue
		}
		if err := l.apply(row[0]%100, row[1]%accountCount, row[2]%accountCount, row[3]%501); err != nil {
			l.rejected[err.Error()]++
			var short insufficientFunds
			if errors.As(err, &short) {
				l.shortfall += short.needed - short.available
			}
		}
	}

	var frozenCount, closedCount, held, postings int
	ids := make([]int, 0, len(l.accounts))
	for id, a := range l.accounts {
		ids = append(ids, id)
		held += a.balance
		postings += a.postings
		switch a.status {
		case frozen:
			frozenCount++
		case closed:
			closedCount++
		}
	}
	fmt.Printf("events: %d\n", eventCount)
	fmt.Printf("accounts: %d (%d frozen, %d closed)\n", len(l.accounts), frozenCount, closedCount)
	fmt.Printf("deposited: %d\n", l.deposited)
	fmt.Printf("withdrawn: %d\n", l.withdrawn)
	fmt.Printf("transferred: %d\n", l.transferred)
	fmt.Printf("interest: %d\n", l.interest)
	fmt.Printf("held: %d\n", held)
	fmt.Printf("postings: %d\n", postings)
	fmt.Printf("missing for rejected payouts: %d\n", l.shortfall)
	reasons := make([]string, 0, len(l.rejected))
	for r := range l.rejected {
		reasons = append(reasons, r)
	}
	sort.Strings(reasons)
	for _, r := range reasons {
		fmt.Printf("rejected, %s: %d\n", r, l.rejected[r])
	}
	sort.Slice(ids, func(i, j int) bool {
		a, b := l.accounts[ids[i]], l.accounts[ids[j]]
		if a.balance != b.balance {
			return a.balance > b.balance
		}
		return ids[i] < ids[j]
	})
	for _, id := range ids[:min(3, len(ids))] {
		fmt.Printf("richest #%d: %d\n", id, l.accounts[id].balance)
	}
}
