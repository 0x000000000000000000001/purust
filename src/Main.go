package Main

import "os"

func CliArgs() []string {
	if len(os.Args) <= 1 {
		return []string{}
	}
	out := make([]string, len(os.Args)-1)
	copy(out, os.Args[1:])
	return out
}

func ExitFailure() {
	os.Exit(1)
}
