package main

import (
	"errors"
	"flag"
	"fmt"
	"michael/mgstests/internal/file"
	"michael/mgstests/internal/test"
	"os"
	"runtime"
	"sync"
	"sync/atomic"
)

const (
	colorRed   = "\033[0;31m"
	colorGreen = "\033[32m"
	colorNone  = "\033[0m"
)

func main() {
	// TODO: Ensure that tests are run from the root of the project and that the compiler executable exits

	testpathFlag := flag.String("path", "./tests/inputs", "The path to the tests to run - can either be a specific mgs file or a directory")
	flag.Parse()

	tests, err := file.LoadTests(*testpathFlag)
	if err != nil {
		fmt.Printf("Failed to process tests: %v\n", err)
		os.Exit(1)
	}

	var waitGroup sync.WaitGroup
	threadLimiter := make(chan struct{}, runtime.NumCPU())

	var failedTests atomic.Int32
	for _, t := range tests {
		// Write to the threadLimiter channel so that this will block when the channel is full
		threadLimiter <- struct{}{}

		waitGroup.Go(func() {
			// Once this func has finished, free one on the threadLimiter slots
			defer func() { <-threadLimiter }()

			if err := setupAndRunTest(&t); err != nil {
				fmt.Printf("%s[FAILED]:\t%s\n%v%s\n", colorRed, *t.Name, err, colorNone)
				failedTests.Add(1)
				return
			}
			fmt.Printf("%s[PASSED]:\t%s%s\n", colorGreen, *t.Name, colorNone)
		})
	}
	waitGroup.Wait()

	if numFailed := failedTests.Load(); numFailed != 0 {
		fmt.Printf("Not all tests passed, %d out of %d failed\n", numFailed, len(tests))
		os.Exit(1)
	}

	fmt.Printf("All tests passed!\n")
}

func setupAndRunTest(t *test.Test) error {
	tempFiles := make([]*os.File, len(t.Modules))

	var err error
	for i := range tempFiles {
		tempFiles[i], err = os.CreateTemp("", "*.mgs")
		if err != nil {
			return errors.Join(errors.New("failed to create temporary file for test"), err)
		}
	}

	defer func() {
		for _, file := range tempFiles {
			file.Close()
			os.Remove(file.Name())
		}
	}()

	return t.Run(tempFiles)
}
