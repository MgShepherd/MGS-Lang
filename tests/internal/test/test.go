package test

import (
	"bytes"
	"errors"
	"fmt"
	"michael/mgstests/internal/utils"
	"os"
	"os/exec"
	"strings"
)

type Test struct {
	Name             *string
	ExitCode         *int
	CompilationError *string
	StdoutOutput     *string
	Modules          []string
}

const buildPath = "./build/"
const compilerExecName = "mgs"

func (t Test) String() string {
	var sb strings.Builder
	fmt.Fprintf(&sb, "TEST\nName: %s\nExpected Exit Code: %d\n", *t.Name, *t.ExitCode)

	for _, module := range t.Modules {
		fmt.Fprintf(&sb, "%s\n", module)
	}

	return sb.String()
}

func (t Test) Run(outFiles []*os.File) error {
	if len(outFiles) != len(t.Modules) {
		return errors.New("number of output files does not match number of modules")
	}

	compileCmd := exec.Command(fmt.Sprintf("%s%s", buildPath, compilerExecName))
	for i, module := range t.Modules {
		_, err := outFiles[i].WriteString(module)
		if err != nil {
			return errors.Join(errors.New("failed to write test data to file"), err)
		}

		compileCmd.Args = append(compileCmd.Args, outFiles[i].Name())
	}
	compileCmd.Args = append(compileCmd.Args, fmt.Sprintf("--output-folder=%s", buildPath))

	var stderr bytes.Buffer
	compileCmd.Stderr = &stderr

	if err := compileCmd.Run(); err != nil {
		_, ok := err.(*exec.ExitError)
		if !ok {
			return errors.New("failed to run compilation command")
		}

		if t.CompilationError != nil {
			if strings.Contains(stderr.String(), *t.CompilationError) {
				return nil
			}

			return fmt.Errorf("[ERROR]:\tExpected compilation error to include: \"%s\", but error was:\n%s", *t.CompilationError, stderr.String())
		}
		return errors.New(stderr.String())
	}

	if t.CompilationError != nil {
		return fmt.Errorf("[ERROR]:\tExpected compilation error, but code compiled successfully")
	}

	// TODO: We are currently always naming the exectuable based on the first provided file name, is there a better approach for this
	fileNameNoExt := utils.GetFileNameWithoutExtension(outFiles[0].Name())
	defer os.Remove(fmt.Sprintf("%s%s.o", buildPath, fileNameNoExt))
	defer os.Remove(fmt.Sprintf("%s%s", buildPath, fileNameNoExt))

	runCmd := exec.Command(fmt.Sprintf("%s%s", buildPath, fileNameNoExt))
	stderr, stdout := bytes.Buffer{}, bytes.Buffer{}
	runCmd.Stderr = &stderr
	runCmd.Stdout = &stdout

	returnCode := 0
	if err := runCmd.Run(); err != nil {
		exitErr, ok := err.(*exec.ExitError)
		if !ok {
			return errors.New("failed to run executable")
		}

		returnCode = exitErr.ExitCode()
	}

	if t.StdoutOutput != nil && !strings.Contains(stdout.String(), *t.StdoutOutput) {
		return fmt.Errorf("[ERROR]:\tExpected program to include output %s, but output was: %s", *t.StdoutOutput, stdout.String())
	}

	if t.ExitCode != nil && returnCode != *t.ExitCode {
		return fmt.Errorf("[ERROR]:\tExpected program to exit with code: %d, but got %d", *t.ExitCode, returnCode)
	}

	return nil
}
