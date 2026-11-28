// A bank ledger: a day's deposits, withdrawals and transfers booked into a map of accounts,
// refusing anything that would overdraw, and summed up in a report.
package main

import (
	"cmp"
	"fmt"
	"slices"

	"holdout/random"
)

type kind int

const (
	deposit kind = iota
	withdrawal
	transfer
)

type transaction struct {
	kind      kind
	account   string
	recipient string
	cents     int
}

type account struct {
	balance, deposited, withdrawn, transferredIn, transferredOut, rejected int
}

type ledger struct {
	accounts map[string]*account
	rejected int
}

func (l *ledger) named(name string) *account {
	a, ok := l.accounts[name]
	if !ok {
		a = &account{}
		l.accounts[name] = a
	}
	return a
}

func (l *ledger) record(t transaction) {
	from := l.named(t.account)
	switch t.kind {
	case deposit:
		from.balance += t.cents
		from.deposited += t.cents
	case withdrawal:
		if from.balance < t.cents {
			l.refuse(from)
			return
		}
		from.balance -= t.cents
		from.withdrawn += t.cents
	case transfer:
		if t.recipient == t.account || from.balance < t.cents {
			l.refuse(from)
			return
		}
		to := l.named(t.recipient)
		from.balance -= t.cents
		from.transferredOut += t.cents
		to.balance += t.cents
		to.transferredIn += t.cents
	}
}

func (l *ledger) refuse(a *account) {
	a.rejected++
	l.rejected++
}

func money(cents int) string {
	return fmt.Sprintf("%d.%02d", cents/100, cents%100)
}

func main() {
	transactionCount := random.Size(4000000)
	names := make([]string, 2000)
	for i := range names {
		names[i] = fmt.Sprintf("acct-%04d", i)
	}
	s := random.NewStream(31)
	transactions := make([]transaction, transactionCount)
	for i := range transactions {
		k := s.Below(10)
		t := transaction{account: names[s.Below(len(names))], cents: s.Below(1000) + 1}
		switch {
		case k < 4:
			t.kind = deposit
		case k < 7:
			t.kind = withdrawal
		default:
			t.kind = transfer
			t.recipient = names[s.Below(len(names))]
		}
		transactions[i] = t
	}

	l := &ledger{accounts: make(map[string]*account)}
	for _, t := range transactions {
		l.record(t)
	}

	type named struct {
		name string
		*account
	}
	accounts := make([]named, 0, len(l.accounts))
	var deposited, withdrawn, transferred, held int
	for name, a := range l.accounts {
		accounts = append(accounts, named{name, a})
		deposited += a.deposited
		withdrawn += a.withdrawn
		transferred += a.transferredOut
		held += a.balance
	}
	fmt.Printf("accounts %d, transactions %d, rejected %d\n", len(l.accounts), transactionCount, l.rejected)
	fmt.Printf("deposited %s, withdrawn %s, transferred %s\n", money(deposited), money(withdrawn), money(transferred))
	fmt.Println("held", money(held))
	fmt.Println("richest:")
	slices.SortFunc(accounts, func(a, b named) int {
		return cmp.Or(cmp.Compare(b.balance, a.balance), cmp.Compare(a.name, b.name))
	})
	for _, a := range accounts[:min(5, len(accounts))] {
		fmt.Println(a.name, money(a.balance))
	}
	fmt.Println("most refused:")
	slices.SortFunc(accounts, func(a, b named) int {
		return cmp.Or(cmp.Compare(b.rejected, a.rejected), cmp.Compare(a.name, b.name))
	})
	for _, a := range accounts[:min(5, len(accounts))] {
		fmt.Println(a.name, a.rejected)
	}
}
