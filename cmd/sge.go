package cmd

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/spf13/cobra"
	"github.com/spf13/viper"
)

const sgeTemplate string = `#!/bin/bash
#$ -N {{.JobName | shquote}}
#$ -o grid.out
#$ -V
#$ -j y
{{- if .Config.Parallel}}
#$ -pe orte {{.Config.Threads}}{{end}}
#$ -wd {{.WorkingDirectory | shquote}}

{{range .Command}}{{. | shquote}} {{end}}
`

func NewSgeCmd() *cobra.Command {
	cmd := &cobra.Command{
		Use:     "sge [flags] <model> [<model>...]",
		Short:   "Run models on the Sun Grid Engine",
		Example: fmt.Sprintf(runExamples, "sge"),
		Run:     sge,
	}

	//String Variables
	cmd.PersistentFlags().String("bbi_binary", "",
		"bbi executable to use in the SGE submission script (default: current process's executable)")
	errpanic(viper.BindPFlag("bbi_binary", cmd.PersistentFlags().Lookup("bbi_binary")))

	const gridNamePrefixIdentifier string = "grid_name_prefix"
	cmd.PersistentFlags().String(gridNamePrefixIdentifier, "",
		"prefix to add to the name of submitted jobs")
	errpanic(viper.BindPFlag(gridNamePrefixIdentifier, cmd.PersistentFlags().Lookup(gridNamePrefixIdentifier)))

	return cmd
}

func sge(_ *cobra.Command, args []string) {
	gs := &gridSpec{
		Name:               "SGE",
		Template:           sgeTemplate,
		SubmitCommand:      "qsub",
		IgnoreError:        sgeIgnoreError,
		CheckSubmitCommand: checkNotSlurmQsub,
	}
	gs.run(args)
}

// checkNotSlurmQsub returns an error if qsub, found at path, looks like the
// qsub wrapper that Slurm ships.  Submitting through that wrapper does not
// abort, but the jobs do not entirely behave as with SGE (especially with
// --parallel), so point the user to slurm mode instead.  The wrapper is
// recognized by sbatch living in the same directory, whether that of path or
// that of the file path links to.
func checkNotSlurmQsub(path string) error {
	dirs := []string{filepath.Dir(path)}
	if resolved, err := filepath.EvalSymlinks(path); err == nil {
		dirs = append(dirs, filepath.Dir(resolved))
	}

	for _, dir := range dirs {
		if info, err := os.Stat(filepath.Join(dir, "sbatch")); err == nil && !info.IsDir() {
			return fmt.Errorf("qsub at %s appears to be Slurm's qsub wrapper "+
				"(sbatch is in the same directory); use slurm mode instead", path)
		}
	}

	return nil
}

func sgeIgnoreError(_ error, output string) bool {
	// Ignore the error that occurs when no workers are available yet.
	return strings.Contains(output, "job is not allowed to run in any queue")
}
