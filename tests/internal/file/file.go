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

const (
	mgsExtension              = "mgs"
	directiveOpeningSymbolLen = 2
	directiveMinComponents    = 2
)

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
	if err != nil {
		return []test.Test{}, errors.Join(fmt.Errorf("failed to read test directory: %s", testPath), err)
	}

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
	var currentModule strings.Builder

	for _, nextLine := range strings.Split(string(data), "\n") {
		nextLine := strings.TrimSpace(nextLine)

		// When we hit a test directive, this means we are processing a new test and must add the previous test
		if isTestDirective(nextLine) && currentModule.Len() > 0 {
			currentTest.Modules = append(currentTest.Modules, currentModule.String())
			tests = append(tests, currentTest)
			currentModule.Reset()
			currentTest = test.Test{}
		}

		if err := processLine(&currentTest, &currentModule, nextLine, testFile.Name()); err != nil {
			return []test.Test{}, err
		}
	}

	// Process last test in the file
	if currentModule.Len() != 0 {
		currentTest.Modules = append(currentTest.Modules, currentModule.String())
		tests = append(tests, currentTest)
	}

	return tests, nil
}

func processLine(currentTest *test.Test, currentModule *strings.Builder, line, fileName string) error {
	if len(line) >= directiveOpeningSymbolLen && line[:directiveOpeningSymbolLen] == "--" {
		return processDirectiveLine(currentTest, currentModule, line, fileName)
	}

	if len(line) <= 0 {
		return nil
	}

	if _, err := currentModule.WriteString(line); err != nil {
		return errors.Join(fmt.Errorf("failed to append line to test body"), err)
	}

	if _, err := currentModule.WriteRune('\n'); err != nil {
		return errors.Join(fmt.Errorf("failed to append newline to test body"), err)
	}

	return nil
}

func processDirectiveLine(t *test.Test, currentModule *strings.Builder, directiveLine, fileName string) error {
	elements := strings.Fields(directiveLine)
	if len(elements) < directiveMinComponents {
		return fmt.Errorf("no directive provided after -- in test header")
	}

	switch elements[1] {
	case "TEST":
		return processTestDirective(t, elements, fileName)
	case "EXPECTED_STATUS_CODE":
		return processStatusCodeDirective(t, elements)
	case "EXPECTED_COMPILATION_ERROR":
		return processCompilationErrorDirective(t, elements)
	case "EXPECTED_STDOUT":
		return processStdoutDirective(t, elements)
	case "MODULE":
		return processModuleDirective(t, currentModule, elements)
	default:
		return fmt.Errorf("unknown directive: %s", elements[1])
	}
}

func processTestDirective(t *test.Test, elements []string, fileName string) error {
	if t.Name != nil {
		return fmt.Errorf("multiple TEST directives provided in same test header")
	}

	nameStartIdx := directiveOpeningSymbolLen
	if len(elements) <= nameStartIdx {
		return fmt.Errorf("empty test name provided in TEST directive")
	}

	testName := strings.Join(elements[nameStartIdx:], " ")
	t.Name = new(fmt.Sprintf("%s: %s", fileName, testName))

	return nil
}

func processStatusCodeDirective(t *test.Test, elements []string) error {
	if t.ExitCode != nil {
		return fmt.Errorf("multiple EXPECTED_STATUS_CODE directives provided in same test header")
	}

	if t.CompilationError != nil {
		return fmt.Errorf("test directive cannot include both an EXPECTED_STATUS_CODE and EXPECTED_COMPILATION_ERROR")
	}

	exitCodeIdx := directiveMinComponents
	if len(elements) != exitCodeIdx+1 {
		return fmt.Errorf("invalid EXPECTED_STATUS_CODE directive")
	}

	exitCode, err := strconv.Atoi(elements[exitCodeIdx])
	if err != nil {
		return fmt.Errorf("failed to convert EXPECTED_STATUS_CODE value into integer")
	}

	t.ExitCode = new(exitCode)

	return nil
}

func processCompilationErrorDirective(t *test.Test, elements []string) error {
	if t.CompilationError != nil {
		return fmt.Errorf("multiple EXPECTED_COMPILATION_ERROR directives in the same test header")
	}

	if t.ExitCode != nil {
		return fmt.Errorf("test directive cannot include both an EXPECTED_STATUS_CODE and EXPECTED_COMPILATION_ERROR")
	}

	msgStartIdx := 2
	if len(elements) <= msgStartIdx {
		return fmt.Errorf("provided empty name in EXPECTED_COMPILATION_ERROR directive")
	}

	t.CompilationError = new(strings.Join(elements[msgStartIdx:], " "))

	return nil
}

func processStdoutDirective(t *test.Test, elements []string) error {
	if t.StdoutOutput != nil {
		return fmt.Errorf("multiple EXPECTED_STDOUT directives in the same test header")
	}

	msgStartIdx := 2
	if len(elements) <= msgStartIdx {
		return fmt.Errorf("provided empty message in EXPECTED_STDOUT directive")
	}

	t.StdoutOutput = new(strings.Join(elements[msgStartIdx:], " "))

	return nil
}

func processModuleDirective(t *test.Test, currentModule *strings.Builder, elements []string) error {
	if len(elements) > directiveMinComponents {
		return errors.New("module directive should only include MODULE keyword")
	}

	if currentModule.Len() <= 0 {
		return errors.New("module directive found when existing module is empty")
	}

	t.Modules = append(t.Modules, currentModule.String())
	currentModule.Reset()

	return nil
}

func isTestDirective(line string) bool {
	fields := strings.Fields(line)
	if len(fields) <= directiveMinComponents || fields[0] != "--" {
		return false
	}

	return fields[1] == "TEST"
}
