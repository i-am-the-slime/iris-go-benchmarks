// The pricing service by hand with connect-go: the same rules and answers as
// Services.PricingServer, over gRPC, gRPC-Web and Connect on one port, HTTP/2 without TLS.
package main

import (
	"context"
	"errors"
	"fmt"
	"log"
	"net/http"
	"os"
	"slices"
	"strconv"
	"strings"

	"connectrpc.com/connect"

	shopv1 "services/pb/shop/v1"
	"services/pb/shop/v1/shopv1connect"
)

type pricing struct{}

func main() {
	port := "8097"
	if len(os.Args) > 1 {
		port = os.Args[1]
	}
	mux := http.NewServeMux()
	mux.Handle(shopv1connect.NewPricingHandler(pricing{}))
	server := &http.Server{Addr: "127.0.0.1:" + port, Handler: mux, Protocols: new(http.Protocols)}
	server.Protocols.SetHTTP1(true)
	server.Protocols.SetUnencryptedHTTP2(true)
	fmt.Println("pricing on 127.0.0.1:" + port)
	log.Fatal(server.ListenAndServe())
}

func (pricing) Quote(_ context.Context, request *connect.Request[shopv1.QuoteRequest]) (*connect.Response[shopv1.QuoteReply], error) {
	order := request.Msg
	if len(order.Lines) == 0 {
		return nil, invalid("an order needs at least one line")
	}
	for _, line := range order.Lines {
		if line.Quantity <= 0 {
			return nil, invalid("line " + line.Sku + ": quantity must be positive")
		}
		if line.UnitCents < 0 {
			return nil, invalid("line " + line.Sku + ": price can't be negative")
		}
	}
	return connect.NewResponse(priceOrder(order)), nil
}

func (pricing) PriceList(_ context.Context, request *connect.Request[shopv1.PriceListRequest], stream *connect.ServerStream[shopv1.PriceEntry]) error {
	wanted := request.Msg
	if wanted.Count < 0 || wanted.Count > 10000 {
		return invalid(fmt.Sprintf("a price list has 0 to 10000 entries, not %d", wanted.Count))
	}
	for number := int32(1); number <= wanted.Count; number++ {
		listCents := (number*7919)%10000 + 100
		entry := &shopv1.PriceEntry{
			Sku:       wanted.Category + "-" + strconv.Itoa(int(number)),
			ListCents: listCents,
			YourCents: listCents - percent(tierDiscount(wanted.Tier), listCents),
		}
		if err := stream.Send(entry); err != nil {
			return err
		}
	}
	return nil
}

// Pricing, in whole cents, rounding every share down.

func priceOrder(order *shopv1.QuoteRequest) *shopv1.QuoteReply {
	reply := &shopv1.QuoteReply{CategoryTotals: map[string]int32{}}
	volumeDiscount := int32(0)
	for _, line := range order.Lines {
		priced := priceLine(line)
		reply.Lines = append(reply.Lines, priced)
		reply.SubtotalCents += priced.LineCents
		volumeDiscount += priced.DiscountCents
		reply.CategoryTotals[priced.Category] += priced.LineCents - priced.DiscountCents
	}
	tierCents := percent(tierDiscount(order.Customer.GetTier()), reply.SubtotalCents-volumeDiscount)
	for _, coupon := range order.Coupons {
		if (coupon == "SAVE10" || coupon == "FREESHIP") && !slices.Contains(reply.AppliedCoupons, coupon) {
			reply.AppliedCoupons = append(reply.AppliedCoupons, coupon)
		}
	}
	couponCents := int32(0)
	if slices.Contains(reply.AppliedCoupons, "SAVE10") {
		couponCents = percent(10, reply.SubtotalCents-volumeDiscount-tierCents)
	}
	reply.DiscountCents = volumeDiscount + tierCents + couponCents
	if !slices.Contains(reply.AppliedCoupons, "FREESHIP") && reply.SubtotalCents-reply.DiscountCents < 5000 {
		reply.ShippingCents = 499
	}
	if order.Attributes["express"] == "true" {
		reply.ShippingCents += 999
	}
	reply.TaxCents = percent(taxRate(order.Customer.GetCountry()), reply.SubtotalCents-reply.DiscountCents+reply.ShippingCents)
	reply.TotalCents = reply.SubtotalCents - reply.DiscountCents + reply.ShippingCents + reply.TaxCents
	return reply
}

func priceLine(line *shopv1.Line) *shopv1.PricedLine {
	priced := &shopv1.PricedLine{Sku: line.Sku, Quantity: line.Quantity, Category: categoryOf(line.Sku), LineCents: line.Quantity * line.UnitCents}
	if line.Quantity >= 10 {
		priced.DiscountCents = percent(5, priced.LineCents)
	}
	return priced
}

func categoryOf(sku string) string {
	category, _, _ := strings.Cut(sku, "-")
	return category
}

func tierDiscount(tier shopv1.Tier) int32 {
	switch tier {
	case shopv1.Tier_TIER_SILVER:
		return 3
	case shopv1.Tier_TIER_GOLD:
		return 7
	}
	return 0
}

func taxRate(country string) int32 {
	switch country {
	case "DE":
		return 19
	case "FR":
		return 20
	case "NL":
		return 21
	case "US":
		return 7
	}
	return 0
}

func percent(rate int32, cents int32) int32 { return cents * rate / 100 }

func invalid(message string) error {
	return connect.NewError(connect.CodeInvalidArgument, errors.New(message))
}
