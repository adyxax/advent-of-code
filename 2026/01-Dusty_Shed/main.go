package main

import (
	"bufio"
	"cmp"
	"fmt"
	"os"
	"slices"
	"strconv"
	"strings"
)

type entry struct {
	id, count int
}

func parseInputFile(filename string) ([]entry, error) {
	f, err := os.Open(filename)
	if err != nil {
		return nil, fmt.Errorf("failed to open file: %w", err)
	}
	defer f.Close()

	var ids []int
	sc := bufio.NewScanner(f)
	for lineNo := 1; sc.Scan(); lineNo++ {
		line := strings.TrimSpace(sc.Text())
		if line == "" {
			continue
		}
		n, err := strconv.Atoi(line)
		if err != nil {
			return nil, fmt.Errorf("%s:%d: %w", filename, lineNo, err)
		}
		ids = append(ids, n)
	}

	slices.Sort(ids)
	var counts []entry
	for i := 0; i < len(ids); {
		j := i
		for j < len(ids) && ids[j] == ids[i] {
			j++
		}
		counts = append(counts, entry{ids[i], j - i})
		i = j
	}
	slices.SortFunc(counts, func(a, b entry) int {
		return cmp.Or(
			cmp.Compare(a.count, b.count), // ascending count
			cmp.Compare(a.id, b.id),       // ascending id
		)
	})
	return counts, sc.Err()
}

func main() {
	ids, err := parseInputFile("input")
	if err != nil {
		fmt.Fprintf(os.Stderr, "failed to parse input file: %s", err)
		os.Exit(1)
	}
	fmt.Printf("first: %d\n", compute1(ids))
	fmt.Printf("second: %d\n", compute2(ids))
}
