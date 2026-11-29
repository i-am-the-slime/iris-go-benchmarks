// Config validation: generated service configurations are checked field by field, collecting
// every problem, then valid services are checked for dependencies on unknown services.
//
// Fairness: the PureScript collects errors applicatively in V with a Variant of error kinds and
// keeps known names in a Data.Set; the Go twin appends to an error slice of tagged structs and uses
// a map[string]struct{} as the set.
package main

import (
	"fmt"
	"strconv"
	"strings"

	"holdout3/random"
)

type errorKind int

const (
	missingField errorKind = iota
	notANumber
	outOfRange
	badName
	unknownDependency
)

type configError struct {
	kind   errorKind
	field  string
	text   string
	value  int
	detail string
}

type serviceConfig struct {
	name            string
	port            int
	replicas        int
	memoryMegabytes int
	owner           string
	dependsOn       []string
}

func main() {
	configCount := random.Size(500000)
	raws := generateRawConfigs(configCount)

	var allErrors []configError
	var valid []serviceConfig
	for _, raw := range raws {
		config, errs := validateFields(raw)
		if len(errs) > 0 {
			allErrors = append(allErrors, errs...)
			continue
		}
		valid = append(valid, config)
	}

	known := make(map[string]struct{}, len(valid))
	for _, s := range valid {
		known[s.name] = struct{}{}
	}

	var ready []serviceConfig
	for _, s := range valid {
		errs := resolveDependencies(known, s)
		if len(errs) > 0 {
			allErrors = append(allErrors, errs...)
			continue
		}
		ready = append(ready, s)
	}

	var tally [5]int
	for _, e := range allErrors {
		tally[e.kind]++
	}
	checksum := 0
	for _, s := range ready {
		checksum = random.ChecksumStep(checksum, s.port*s.replicas)
		checksum = random.ChecksumStep(checksum, s.memoryMegabytes)
		checksum = random.ChecksumStep(checksum, len(s.owner)+len(s.dependsOn))
	}

	fmt.Printf("configs: %d\n", configCount)
	fmt.Printf("valid fields: %d\n", len(valid))
	fmt.Printf("ready to deploy: %d\n", len(ready))
	fmt.Printf("missing fields: %d\n", tally[missingField])
	fmt.Printf("not numbers: %d\n", tally[notANumber])
	fmt.Printf("out of range: %d\n", tally[outOfRange])
	fmt.Printf("bad names: %d\n", tally[badName])
	fmt.Printf("unknown dependencies: %d\n", tally[unknownDependency])
	fmt.Printf("checksum: %d\n", checksum)
}

// validator collects every problem found while checking one raw configuration.
type validator struct {
	raw    map[string]string
	errors []configError
}

func (v *validator) required(field string) (string, bool) {
	text, ok := v.raw[field]
	if !ok {
		v.errors = append(v.errors, configError{kind: missingField, field: field})
	}
	return text, ok
}

func (v *validator) number(field string, lowest, highest int) int {
	text, ok := v.required(field)
	if !ok {
		return 0
	}
	n, err := strconv.Atoi(text)
	if err != nil {
		v.errors = append(v.errors, configError{kind: notANumber, field: field, text: text})
		return 0
	}
	if n < lowest || n > highest {
		v.errors = append(v.errors, configError{kind: outOfRange, field: field, value: n})
	}
	return n
}

func (v *validator) name() string {
	name, ok := v.required("name")
	if ok && !wellFormedName(name) {
		v.errors = append(v.errors, configError{kind: badName, text: name})
	}
	return name
}

func isLowercaseLetter(c byte) bool { return c >= 'a' && c <= 'z' }

func wellFormedName(name string) bool {
	if name == "" || !isLowercaseLetter(name[0]) {
		return false
	}
	for i := 0; i < len(name); i++ {
		c := name[i]
		if !isLowercaseLetter(c) && !(c >= '0' && c <= '9') && c != '-' {
			return false
		}
	}
	return true
}

func validateFields(raw map[string]string) (serviceConfig, []configError) {
	v := &validator{raw: raw}
	config := serviceConfig{
		name:            v.name(),
		port:            v.number("port", 1, 65535),
		replicas:        v.number("replicas", 1, 10),
		memoryMegabytes: v.number("memory", 128, 8192),
	}
	config.owner, _ = v.required("owner")
	if deps, ok := raw["depends-on"]; ok {
		config.dependsOn = strings.Split(deps, ",")
	}
	return config, v.errors
}

func resolveDependencies(known map[string]struct{}, s serviceConfig) []configError {
	var errs []configError
	for _, dep := range s.dependsOn {
		if _, ok := known[dep]; !ok {
			errs = append(errs, configError{kind: unknownDependency, text: s.name, detail: dep})
		}
	}
	return errs
}

// generateRawConfigs makes every configuration from twelve random numbers.
func generateRawConfigs(configCount int) []map[string]string {
	const perConfig = 12
	numbers := random.Ints(4242, configCount*perConfig, 1000000)
	teams := []string{"payments", "search", "platform", "growth", "identity"}
	raws := make([]map[string]string, configCount)
	for i := range raws {
		r := numbers[i*perConfig : (i+1)*perConfig]
		raw := make(map[string]string, 6)
		if r[11]%100 != 0 {
			if r[0]%30 == 0 {
				raw["name"] = "Svc_" + strconv.Itoa(i)
			} else {
				raw["name"] = "svc-" + strconv.Itoa(i)
			}
		}
		switch r[1] % 20 {
		case 0:
			raw["port"] = strconv.Itoa(1+r[2]%65535) + "x"
		case 1:
			raw["port"] = strconv.Itoa(65536 + r[2]%1000)
		default:
			raw["port"] = strconv.Itoa(1 + r[2]%65535)
		}
		raw["replicas"] = strconv.Itoa(r[3] % 12)
		raw["memory"] = strconv.Itoa(64 + r[4]%9000)
		if r[5]%25 != 0 {
			raw["owner"] = teams[r[6]%5]
		}
		if count := r[7] % 4; count > 0 {
			names := make([]string, count)
			for j := range count {
				names[j] = "svc-" + strconv.Itoa(r[8+j]%(configCount+configCount/50))
			}
			raw["depends-on"] = strings.Join(names, ",")
		}
		raws[i] = raw
	}
	return raws
}
