package main

import (
	"testing"
)

var (
	expected1 = 186276
	expected2 = 193050
)

func TestMain(t *testing.T) {
	ids, err := parseInputFile("example")
	if err != nil {
		t.Fatalf("failed to parse input file: %s", err)
	}
	result1 := compute1(ids)
	result2 := compute2(ids)
	if result1 != expected1 {
		t.Fatalf("compute1 failed with %d, expected %d", result1, expected1)
	}
	if result2 != expected2 {
		t.Fatalf("compute2 failed with %d, expected %d", result2, expected2)
	}
}
