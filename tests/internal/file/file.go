package file

import (
	"errors"
	"fmt"
	"michael/mgstests/internal/test"
	"os"
	"path"
	"strconv"
	"strings"
)

const mgsExtension = "mgs"

type File interface {
	Name() string
	IsDir() bool
}

func LoadTests(testPath string) ([]test.Test, error) {
	itemAtPath, err := os.Open(testPath)
	if err != nil {
		return []test.Test{}, errors.Join(fmt.Errorf("failed to read file path: %s", testPath), err)
	}

	fileInfo, err := itemAtPath.Stat()
	if err != nil {
		return []test.Test{}, errors.Join(fmt.Errorf("failed to get information about loaded file"), err)
	}

	if !fileInfo.IsDir() {
		return loadTestFile(path.Dir(testPath), fileInfo)
	}

	entries, err := itemAtPath.ReadDir(0)
	tests := []test.Test{}
	for _, dirEntry := range entries {
		newTests, err := loadTestFile(testPath, dirEntry)
		if err != nil {
			return []test.Test{}, err
		}
		tests = append(tests, newTests...)
	}

	return tests, nil
}

func loadTestFile(basePath string, file File) ([]test.Test, error) {
	nameComponents := strings.Split(file.Name(), ".")
	if file.IsDir() || len(nameComponents) == 1 || nameComponents[len(nameComponents)-1] != mgsExtension {
		return []test.Test{}, fmt.Errorf("file %s is not a valid mgs file", file.Name())
	}

	fileTests, err := processTestFile(basePath, file)
	if err != nil {
		return []test.Test{}, errors.Join(errors.New("failed to process test file"), err)
	}

	return fileTests, nil
}

func processTestFile(basePath string, testFile File) ([]test.Test, error) {
	data, err := os.ReadFile(path.Join(basePath, testFile.Name()))
	if err != nil {
		fmt.Fprintf(os.Stderr, "Failed to read file: %s\n", testFile.Name())
		return []test.Test{}, err
	}

	tests := []test.Test{}
	var currentTest test.Test
	var currentTestBody strings.Builder

	for lineNum, nextLine := range strings.Split(string(data), "\n") {
		nextLine := strings.TrimSpace(nextLine)

		// If we have the header filled for a test, but reach a directive line, we have reached the end of a test block
		// TODO: Rather than checking if the header is filled, maybe better to keep processing until we don't have a directive line in order for better errors
		if currentTest.IsHeaderFilled() && len(nextLine) >= 2 && nextLine[:2] == "--" {
			currentTest.Body = currentTestBody.String()
			if len(currentTest.Body) == 0 {
				return []test.Test{}, fmt.Errorf("Invalid empty body provided for test \"%s\" at line %d", *currentTest.Name, lineNum+1)
			}

			tests = append(tests, currentTest)
			currentTestBody.Reset()
			currentTest = test.Test{}
		}

		// If we have not filled test header, we expect more directives
		if !currentTest.IsHeaderFilled() {
			if err := fillTestHeaderFromDirective(&currentTest, nextLine, testFile.Name()); err != nil {
				return []test.Test{}, errors.Join(fmt.Errorf("Invalid test structure in file %s at line %d", testFile.Name(), lineNum+1), err)
			}
			continue
		}

		if len(nextLine) > 0 {
			if _, err := currentTestBody.WriteString(nextLine); err != nil {
				return []test.Test{}, errors.Join(fmt.Errorf("Failed to append line to test body"), err)
			}
			if _, err = currentTestBody.WriteRune('\n'); err != nil {
				return []test.Test{}, errors.Join(fmt.Errorf("Failed to append newline to test body"), err)
			}
		}
	}

	// Process last test in the file
	if currentTest.IsHeaderFilled() && len(currentTestBody.String()) != 0 {
		currentTest.Body = currentTestBody.String()
		tests = append(tests, currentTest)
		currentTest = test.Test{}
	}

	if !currentTest.IsHeaderEmpty() {
		return []test.Test{}, fmt.Errorf("partially completed test block at end of file")
	}

	return tests, nil
}

func fillTestHeaderFromDirective(t *test.Test, directiveLine, fileName string) error {
	if len(directiveLine) == 0 {
		return nil
	}

	elements := strings.Fields(directiveLine)
	if len(elements) < 1 || elements[0] != "--" {
		return fmt.Errorf("All directive lines in test header must begin with --")
	}

	if len(elements) < 2 {
		return fmt.Errorf("No directive provided after -- in test header")
	}

	switch elements[1] {
	case "TEST":
		return processTestDirective(t, elements, fileName)
	case "EXPECTED_STATUS_CODE":
		return processStatusCodeDirective(t, elements)
	case "EXPECTED_COMPILATION_ERROR":
		return processCompilationErrorDirective(t, elements)
	default:
		return fmt.Errorf("Unknown directive: %s\n", elements[1])
	}
}

func processTestDirective(t *test.Test, elements []string, fileName string) error {
	if t.Name != nil {
		return fmt.Errorf("Multiple TEST directives provided in same test header")
	}

	nameStartIdx := 2
	if len(elements) <= nameStartIdx {
		return fmt.Errorf("Empty test name provided in TEST directive")
	}

	testName := strings.Join(elements[nameStartIdx:], " ")
	t.Name = new(fmt.Sprintf("%s: %s", fileName, testName))

	return nil
}

func processStatusCodeDirective(t *test.Test, elements []string) error {
	if t.ExitCode != nil {
		return fmt.Errorf("Multiple EXPECTED_STATUS_CODE directives provided in same test header")
	}

	if t.CompilationError != nil {
		return fmt.Errorf("Test directive cannot include both an EXPECTED_STATUS_CODE and EXPECTED_COMPILATION_ERROR")
	}

	exitCodeIdx := 2
	if len(elements) != exitCodeIdx+1 {
		return fmt.Errorf("Invalid EXPECTED_STATUS_CODE directive")
	}

	exitCode, err := strconv.Atoi(elements[exitCodeIdx])
	if err != nil {
		return fmt.Errorf("Failed to convert EXPECTED_STATUS_CODE value into integer")
	}

	t.ExitCode = new(exitCode)

	return nil
}

func processCompilationErrorDirective(t *test.Test, elements []string) error {
	if t.CompilationError != nil {
		return fmt.Errorf("Multiple EXPECTED_COMPILATION_ERROR directives in the same test header")
	}

	if t.ExitCode != nil {
		return fmt.Errorf("Test directive cannot include both an EXPECTED_STATUS_CODE and EXPECTED_COMPILATION_ERROR")
	}

	msgStartIdx := 2
	if len(elements) <= msgStartIdx {
		return fmt.Errorf("Provided empty name in EXPECTED_COMPILATION_ERROR directive")
	}

	t.CompilationError = new(strings.Join(elements[msgStartIdx:], " "))

	return nil
}
