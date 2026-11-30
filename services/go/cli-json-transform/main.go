// Reads a JSON array of orders, keeps the paid ones at or above a total, writes a summary of
// each as a JSON array, and says how many it kept.
//
//	cli-json-transform --input orders.json --output paid.json [--min-total 0]
package main

import (
	"encoding/json"
	"flag"
	"fmt"
	"os"
	"slices"
)

type order struct {
	ID       int `json:"id"`
	Customer struct {
		ID      string `json:"id"`
		Name    string `json:"name"`
		Country string `json:"country"`
	} `json:"customer"`
	Status    string `json:"status"`
	CreatedAt string `json:"createdAt"`
	Items     []struct {
		Sku       string `json:"sku"`
		Quantity  int    `json:"quantity"`
		UnitCents int    `json:"unitCents"`
	} `json:"items"`
	Tags []string `json:"tags"`
	Note string   `json:"note"`
}

type summary struct {
	ID         int      `json:"id"`
	Customer   string   `json:"customer"`
	Country    string   `json:"country"`
	Month      string   `json:"month"`
	TotalCents int      `json:"totalCents"`
	ItemCount  int      `json:"itemCount"`
	Skus       []string `json:"skus"`
	Express    bool     `json:"express"`
}

func main() {
	input := flag.String("input", "orders.json", "the orders")
	output := flag.String("output", "paid.json", "where the summaries go")
	minTotal := flag.Int("min-total", 0, "leave out orders below this many cents")
	flag.Parse()

	data, err := os.ReadFile(*input)
	if err != nil {
		fail(err)
	}
	var orders []order
	if err := json.Unmarshal(data, &orders); err != nil {
		fail(err)
	}
	summaries := []summary{}
	keptCents := 0
	for _, each := range orders {
		kept := summarise(each)
		if each.Status == "paid" && kept.TotalCents >= *minTotal {
			summaries = append(summaries, kept)
			keptCents += kept.TotalCents
		}
	}
	out, err := json.Marshal(summaries)
	if err != nil {
		fail(err)
	}
	if err := os.WriteFile(*output, out, 0o644); err != nil {
		fail(err)
	}
	fmt.Printf("kept %d of %d orders, %d cents\n", len(summaries), len(orders), keptCents)
}

func summarise(each order) summary {
	kept := summary{
		ID:       each.ID,
		Customer: each.Customer.ID,
		Country:  each.Customer.Country,
		Month:    each.CreatedAt[:min(7, len(each.CreatedAt))],
		Skus:     []string{},
		Express:  slices.Contains(each.Tags, "express"),
	}
	for _, item := range each.Items {
		kept.TotalCents += item.Quantity * item.UnitCents
		kept.ItemCount += item.Quantity
		kept.Skus = append(kept.Skus, item.Sku)
	}
	return kept
}

func fail(err error) {
	fmt.Fprintln(os.Stderr, err)
	os.Exit(1)
}
