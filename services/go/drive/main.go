// Drives the service benchmarks: checks that two servers answer alike, seeds the to-do store,
// compares JSON files, and loads a Connect service with fixed concurrency for a fixed time.
//
//	drive check-json-api   http://127.0.0.1:A http://127.0.0.1:B
//	drive check-static     http://127.0.0.1:A http://127.0.0.1:B
//	drive check-connect    http://127.0.0.1:A http://127.0.0.1:B
//	drive seed             http://127.0.0.1:A 1000
//	drive same-json        a.json b.json
//	drive load-connect     -url http://127.0.0.1:A -rpc quote|price-list -c 64 -d 10s [-protocol grpc|connect]
//	drive wait             127.0.0.1:A
package main

import (
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"net"
	"net/http"
	"os"
	"reflect"
	"slices"
	"strings"
	"sync"
	"sync/atomic"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	shopv1 "services/pb/shop/v1"
	"services/pb/shop/v1/shopv1connect"
)

func main() {
	if len(os.Args) < 2 {
		fail("usage: drive check-json-api|check-static|check-connect|seed|same-json|load-connect ...")
	}
	arguments := os.Args[2:]
	var err error
	switch os.Args[1] {
	case "check-json-api":
		err = checkJSONAPI(arguments[0], arguments[1])
	case "check-static":
		err = checkStatic(arguments[0], arguments[1])
	case "check-connect":
		err = checkConnect(arguments[0], arguments[1])
	case "seed":
		err = seed(arguments[0], arguments[1])
	case "same-json":
		err = sameJSONFiles(arguments[0], arguments[1])
	case "wait":
		err = waitFor(arguments[0])
	case "load-connect":
		err = loadConnect(arguments)
	default:
		err = fmt.Errorf("unknown command %q", os.Args[1])
	}
	if err != nil {
		fail(err.Error())
	}
}

func fail(message string) {
	fmt.Fprintln(os.Stderr, message)
	os.Exit(1)
}

// ---------------------------------------------------------------------------------------------
// HTTP: the same requests to both servers, the answers compared by status and by JSON value
// (key order aside), or byte for byte when they aren't JSON.

type exchange struct {
	method, path, body string
	headers            map[string]string
}

func checkJSONAPI(left, right string) error {
	exchanges := []exchange{
		{method: "POST", path: "/items", body: `{"title":" Buy milk ","tags":["home"],"priority":2}`},
		{method: "POST", path: "/items", body: `{"title":"Write report","tags":["work","urgent"],"priority":5}`},
		{method: "POST", path: "/items", body: `{"title":"Call mum","tags":[],"priority":1}`},
		{method: "POST", path: "/items", body: `{"title":"   ","tags":[],"priority":1}`},
		{method: "POST", path: "/items", body: `{"title":"Too keen","tags":["a"],"priority":9}`},
		{method: "POST", path: "/items", body: `{"title":"Blank tag","tags":["a",""],"priority":3}`},
		{method: "POST", path: "/items", body: `{"title":"` + strings.Repeat("x", 101) + `","tags":[],"priority":3}`},
		{method: "GET", path: "/items/1"},
		{method: "GET", path: "/items/2"},
		{method: "GET", path: "/items/99"},
		{method: "GET", path: "/items"},
		{method: "GET", path: "/items?tag=work"},
		{method: "GET", path: "/items?done=false&limit=1&offset=1"},
		{method: "PUT", path: "/items/2", body: `{"title":"Write the report","tags":["work"],"priority":4,"done":true}`},
		{method: "PUT", path: "/items/42", body: `{"title":"Nope","tags":[],"priority":4,"done":true}`},
		{method: "PUT", path: "/items/1", body: `{"title":"Buy milk","tags":[],"priority":0,"done":true}`},
		{method: "GET", path: "/items?done=true"},
		{method: "GET", path: "/items?tag=home&done=false"},
		{method: "GET", path: "/items?limit=500&offset=-3"},
		{method: "GET", path: "/stats"},
	}
	return compareExchanges(left, right, exchanges)
}

func checkStatic(left, right string) error {
	return compareExchanges(left, right, []exchange{
		{method: "GET", path: "/plaintext"},
		{method: "GET", path: "/json"},
		{method: "GET", path: "/echo", headers: map[string]string{"x-echo": "hello there"}},
	})
}

func compareExchanges(left, right string, exchanges []exchange) error {
	differences := 0
	for _, each := range exchanges {
		leftStatus, leftBody, err := send(left, each)
		if err != nil {
			return err
		}
		rightStatus, rightBody, err := send(right, each)
		if err != nil {
			return err
		}
		same := leftStatus == rightStatus && sameJSON(leftBody, rightBody)
		verdict := "same"
		if !same {
			verdict = "DIFFERS"
			differences++
		}
		fmt.Printf("%-7s %-4s %-40s %d %s\n", verdict, each.method, each.path, leftStatus, leftBody)
		if !same {
			fmt.Printf("        %-4s %-40s %d %s\n", "", "", rightStatus, rightBody)
		}
	}
	if differences > 0 {
		return fmt.Errorf("%d of %d answers differ", differences, len(exchanges))
	}
	fmt.Printf("all %d answers are the same\n", len(exchanges))
	return nil
}

func send(base string, each exchange) (int, string, error) {
	request, err := http.NewRequest(each.method, base+each.path, strings.NewReader(each.body))
	if err != nil {
		return 0, "", err
	}
	if each.body != "" {
		request.Header.Set("Content-Type", "application/json")
	}
	for name, value := range each.headers {
		request.Header.Set(name, value)
	}
	response, err := http.DefaultClient.Do(request)
	if err != nil {
		return 0, "", err
	}
	defer response.Body.Close()
	body, err := io.ReadAll(response.Body)
	return response.StatusCode, strings.TrimSpace(string(body)), err
}

func sameJSON(left, right string) bool {
	var leftValue, rightValue any
	if json.Unmarshal([]byte(left), &leftValue) != nil || json.Unmarshal([]byte(right), &rightValue) != nil {
		return left == right
	}
	return reflect.DeepEqual(leftValue, rightValue)
}

func sameJSONFiles(left, right string) error {
	leftBytes, err := os.ReadFile(left)
	if err != nil {
		return err
	}
	rightBytes, err := os.ReadFile(right)
	if err != nil {
		return err
	}
	var leftValue, rightValue any
	if err := json.Unmarshal(leftBytes, &leftValue); err != nil {
		return fmt.Errorf("%s: %w", left, err)
	}
	if err := json.Unmarshal(rightBytes, &rightValue); err != nil {
		return fmt.Errorf("%s: %w", right, err)
	}
	if !reflect.DeepEqual(leftValue, rightValue) {
		return fmt.Errorf("%s and %s hold different JSON", left, right)
	}
	fmt.Printf("%s and %s hold the same JSON\n", left, right)
	return nil
}

// seed creates items the way a client would, for loading the read routes.
func seed(base string, countText string) error {
	var count int
	fmt.Sscan(countText, &count)
	tags := []string{"home", "work", "shop", "urgent", "later"}
	for number := range count {
		body := fmt.Sprintf(`{"title":"Task %d","tags":["%s","%s"],"priority":%d}`, number, tags[number%5], tags[(number/5)%5], number%5+1)
		status, answer, err := send(base, exchange{method: "POST", path: "/items", body: body})
		if err != nil {
			return err
		}
		if status != http.StatusCreated {
			return fmt.Errorf("seeding item %d: %d %s", number, status, answer)
		}
	}
	fmt.Printf("seeded %d items at %s\n", count, base)
	return nil
}

// ---------------------------------------------------------------------------------------------
// Connect: the same calls over gRPC to both servers, the answers compared as messages.

func quoteRequests() []*shopv1.QuoteRequest {
	return []*shopv1.QuoteRequest{
		{
			Customer: &shopv1.Customer{Id: "c-1", Tier: shopv1.Tier_TIER_GOLD, Country: "DE"},
			Lines: []*shopv1.Line{
				{Sku: "BOOK-1", Quantity: 2, UnitCents: 1999},
				{Sku: "PEN-7", Quantity: 12, UnitCents: 149},
				{Sku: "BOOK-9", Quantity: 1, UnitCents: 4500},
				{Sku: "MUG", Quantity: 3, UnitCents: 899},
			},
			Coupons:    []string{"SAVE10", "BOGUS", "SAVE10"},
			Attributes: map[string]string{"express": "true", "gift": "yes"},
		},
		{
			Customer: &shopv1.Customer{Id: "c-2", Tier: shopv1.Tier_TIER_REGULAR, Country: "US"},
			Lines:    []*shopv1.Line{{Sku: "PEN-1", Quantity: 1, UnitCents: 250}},
			Coupons:  []string{"FREESHIP"},
		},
		{
			Customer: &shopv1.Customer{Id: "c-3", Tier: shopv1.Tier_TIER_SILVER, Country: "JP"},
			Lines:    []*shopv1.Line{{Sku: "DESK-4", Quantity: 1, UnitCents: 25000}, {Sku: "LAMP-2", Quantity: 10, UnitCents: 1200}},
		},
		{Customer: &shopv1.Customer{Id: "c-4"}},
		{Customer: &shopv1.Customer{Id: "c-5"}, Lines: []*shopv1.Line{{Sku: "PEN-1", Quantity: 0, UnitCents: 250}}},
		benchmarkQuote(),
	}
}

// benchmarkQuote is the order the load uses: twenty lines in five categories, a coupon and two
// attributes.
func benchmarkQuote() *shopv1.QuoteRequest {
	categories := []string{"BOOK", "PEN", "MUG", "DESK", "LAMP"}
	lines := make([]*shopv1.Line, 0, 20)
	for number := range 20 {
		lines = append(lines, &shopv1.Line{
			Sku:       fmt.Sprintf("%s-%d", categories[number%5], number),
			Quantity:  int32(number%13 + 1),
			UnitCents: int32(199 + number*347%5000),
		})
	}
	return &shopv1.QuoteRequest{
		Customer:   &shopv1.Customer{Id: "bench", Tier: shopv1.Tier_TIER_SILVER, Country: "NL"},
		Lines:      lines,
		Coupons:    []string{"SAVE10"},
		Attributes: map[string]string{"express": "false", "channel": "web"},
	}
}

func priceListRequests() []*shopv1.PriceListRequest {
	return []*shopv1.PriceListRequest{
		{Category: "BOOK", Count: 5, Tier: shopv1.Tier_TIER_GOLD},
		{Category: "PEN", Count: 0},
		{Category: "MUG", Count: 1000, Tier: shopv1.Tier_TIER_SILVER},
		{Category: "X", Count: 10001},
	}
}

func pricingClient(base string, options ...connect.ClientOption) shopv1connect.PricingClient {
	return shopv1connect.NewPricingClient(h2cClient(), base, append([]connect.ClientOption{connect.WithGRPC()}, options...)...)
}

func h2cClient() *http.Client {
	return &http.Client{Transport: &http.Transport{
		Protocols:           h2cOnly(),
		MaxIdleConnsPerHost: 1024,
	}}
}

func h2cOnly() *http.Protocols {
	protocols := new(http.Protocols)
	protocols.SetUnencryptedHTTP2(true)
	return protocols
}

func checkConnect(left, right string) error {
	ctx := context.Background()
	leftClient, rightClient := pricingClient(left), pricingClient(right)
	differences, calls := 0, 0
	for _, request := range quoteRequests() {
		leftReply, leftErr := leftClient.Quote(ctx, connect.NewRequest(request))
		rightReply, rightErr := rightClient.Quote(ctx, connect.NewRequest(request))
		same := sameOutcome(leftErr, rightErr) && (leftErr != nil || proto.Equal(leftReply.Msg, rightReply.Msg))
		calls++
		differences += report("Quote "+request.Customer.Id, same, leftReply, leftErr, rightReply, rightErr)
	}
	for _, request := range priceListRequests() {
		leftEntries, leftErr := collect(ctx, leftClient, request)
		rightEntries, rightErr := collect(ctx, rightClient, request)
		same := sameOutcome(leftErr, rightErr) && slices.EqualFunc(leftEntries, rightEntries, func(a, b *shopv1.PriceEntry) bool { return proto.Equal(a, b) })
		calls++
		differences += report(fmt.Sprintf("PriceList %s %d", request.Category, request.Count), same, len(leftEntries), leftErr, len(rightEntries), rightErr)
	}
	if differences > 0 {
		return fmt.Errorf("%d of %d calls differ", differences, calls)
	}
	fmt.Printf("all %d calls answer the same\n", calls)
	return nil
}

func collect(ctx context.Context, client shopv1connect.PricingClient, request *shopv1.PriceListRequest) ([]*shopv1.PriceEntry, error) {
	stream, err := client.PriceList(ctx, connect.NewRequest(request))
	if err != nil {
		return nil, err
	}
	var entries []*shopv1.PriceEntry
	for stream.Receive() {
		entries = append(entries, proto.Clone(stream.Msg()).(*shopv1.PriceEntry))
	}
	return entries, stream.Err()
}

func sameOutcome(left, right error) bool {
	if left == nil || right == nil {
		return left == nil && right == nil
	}
	var leftError, rightError *connect.Error
	return errors.As(left, &leftError) && errors.As(right, &rightError) && leftError.Code() == rightError.Code() && leftError.Message() == rightError.Message()
}

func report(name string, same bool, leftAnswer any, leftErr error, rightAnswer any, rightErr error) int {
	verdict := "same"
	if !same {
		verdict = "DIFFERS"
	}
	fmt.Printf("%-7s %-24s %s\n", verdict, name, describe(leftAnswer, leftErr))
	if !same {
		fmt.Printf("        %-24s %s\n", "", describe(rightAnswer, rightErr))
		return 1
	}
	return 0
}

func describe(answer any, err error) string {
	if err != nil {
		return err.Error()
	}
	if reply, ok := answer.(*connect.Response[shopv1.QuoteReply]); ok {
		return fmt.Sprintf("total %d, %d lines, categories %v, coupons %v", reply.Msg.TotalCents, len(reply.Msg.Lines), reply.Msg.CategoryTotals, reply.Msg.AppliedCoupons)
	}
	return fmt.Sprintf("%v entries", answer)
}

// ---------------------------------------------------------------------------------------------
// Load: a fixed number of workers calling as fast as they can for a fixed time.

func loadConnect(arguments []string) error {
	flags := flag.NewFlagSet("load-connect", flag.ExitOnError)
	base := flags.String("url", "http://127.0.0.1:8097", "the server")
	rpc := flags.String("rpc", "quote", "quote or price-list")
	concurrency := flags.Int("c", 64, "workers, each with a call in flight")
	duration := flags.Duration("d", 10*time.Second, "how long to load")
	warmup := flags.Duration("warmup", 2*time.Second, "load first, without measuring")
	protocol := flags.String("protocol", "grpc", "grpc, connect (binary) or connect-json")
	entries := flags.Int("entries", 100, "price-list entries per call")
	asJSON := flags.Bool("json", false, "print the result as JSON, in oha's shape")
	connections := flags.Int("conns", 1, "client connections the workers share out")
	flags.Parse(arguments)

	options := []connect.ClientOption{}
	if *protocol == "connect-json" {
		options = append(options, connect.WithProtoJSON())
	}
	clients := make([]shopv1connect.PricingClient, max(1, *connections))
	for index := range clients {
		clients[index] = shopv1connect.NewPricingClient(h2cClient(), *base, options...)
		if *protocol == "grpc" {
			clients[index] = pricingClient(*base)
		}
	}
	call := func(ctx context.Context, worker int) (int, error) {
		client := clients[worker%len(clients)]
		if *rpc == "quote" {
			_, err := client.Quote(ctx, connect.NewRequest(benchmarkQuote()))
			return 1, err
		}
		got, err := collect(ctx, client, &shopv1.PriceListRequest{Category: "BOOK", Count: int32(*entries), Tier: shopv1.Tier_TIER_GOLD})
		return len(got), err
	}
	hammer(call, *concurrency, *warmup)
	calls, messages, failures, latencies := hammer(call, *concurrency, *duration)
	slices.Sort(latencies)
	seconds := duration.Seconds()
	if *asJSON {
		return json.NewEncoder(os.Stdout).Encode(map[string]any{
			"summary":            map[string]any{"requestsPerSec": float64(calls) / seconds, "messagesPerSec": float64(messages) / seconds, "failures": failures},
			"latencyPercentiles": map[string]any{"p50": quantile(latencies, 0.50).Seconds(), "p99": quantile(latencies, 0.99).Seconds()},
		})
	}
	fmt.Printf("%s %s c=%d %s: %.0f calls/s, %.0f messages/s, p50 %s, p99 %s, %d failed\n",
		*rpc, *protocol, *concurrency, duration, float64(calls)/seconds, float64(messages)/seconds,
		quantile(latencies, 0.50), quantile(latencies, 0.99), failures)
	return nil
}

func hammer(call func(context.Context, int) (int, error), concurrency int, duration time.Duration) (int64, int64, int64, []time.Duration) {
	ctx, cancel := context.WithTimeout(context.Background(), duration)
	defer cancel()
	var calls, messages, failures atomic.Int64
	perWorker := make([][]time.Duration, concurrency)
	var workers sync.WaitGroup
	for worker := range concurrency {
		workers.Go(func() {
			for ctx.Err() == nil {
				started := time.Now()
				received, err := call(ctx, worker)
				if ctx.Err() != nil {
					return
				}
				if err != nil {
					if failures.Add(1) == 1 {
						fmt.Fprintln(os.Stderr, "first failure:", err)
					}
					continue
				}
				perWorker[worker] = append(perWorker[worker], time.Since(started))
				calls.Add(1)
				messages.Add(int64(received))
			}
		})
	}
	workers.Wait()
	return calls.Load(), messages.Load(), failures.Load(), slices.Concat(perWorker...)
}

func quantile(sorted []time.Duration, q float64) time.Duration {
	if len(sorted) == 0 {
		return 0
	}
	return sorted[int(q*float64(len(sorted)-1))].Round(time.Microsecond)
}

// waitFor waits up to ten seconds for a server to accept connections.
func waitFor(address string) error {
	deadline := time.Now().Add(10 * time.Second)
	for time.Now().Before(deadline) {
		if connection, err := net.DialTimeout("tcp", address, time.Second); err == nil {
			connection.Close()
			return nil
		}
		time.Sleep(20 * time.Millisecond)
	}
	return fmt.Errorf("nothing listens on %s", address)
}
