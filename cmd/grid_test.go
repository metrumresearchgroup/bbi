package cmd

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/metrumresearchgroup/bbi/configlib"
	"github.com/metrumresearchgroup/bbi/utils"

	"github.com/metrumresearchgroup/wrapt"
)

func Test_gridengineJobName(t *testing.T) {
	type args struct {
		model *NonMemModel
	}
	tests := []struct {
		name    string
		args    args
		want    string
		wantErr bool
	}{
		{
			name: "No prefix present",
			args: args{
				model: &NonMemModel{
					FileName: "meow",
				},
			},
			want:    "Run_meow",
			wantErr: false,
		},
		{
			name: "Prefix Present",
			args: args{
				model: &NonMemModel{
					FileName: "meow",
					Configuration: configlib.Config{
						GridNamePrefix: "test",
					},
				},
			},
			want:    "test_Run_meow",
			wantErr: false,
		},
	}

	testId := "UNIT-CMD-005"
	for _, tt := range tests {
		t.Run(utils.AddTestId(tt.name, testId), func(t *testing.T) {
			got, err := gridengineJobName(tt.args.model)
			if (err != nil) != tt.wantErr {
				t.Errorf("gridengineJobName() error = %v, wantErr %v", err, tt.wantErr)

				return
			}
			if got != tt.want {
				t.Errorf("gridengineJobName() got = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestBbiBinaryOverride(tt *testing.T) {
	id := "UNIT-CMD-006"
	tt.Run(utils.AddTestId("", id), func(tt *testing.T) {
		t := wrapt.WrapT(tt)

		model := NonMemModel{
			FileName:  "foo",
			OutputDir: "bar",
			Configuration: configlib.Config{
				BbiBinary: "fakebbi",
			},
		}

		content, err := generateBbiScript(sgeTemplate, model)
		t.R.NoError(err)
		t.R.Contains(string(content), "fakebbi nonmem run")
	})
}

// writeExecutable creates an empty executable file at path.
func writeExecutable(t *wrapt.T, path string) {
	t.Helper()
	t.R.NoError(os.MkdirAll(filepath.Dir(path), 0o755))
	t.R.NoError(os.WriteFile(path, []byte("#!/bin/sh\n"), 0o755)) // nolint:gosec
}

func TestCheckSubmitCommand(tt *testing.T) {
	id := "UNIT-CMD-008"

	sge := func() *gridSpec {
		return &gridSpec{Name: "SGE", SubmitCommand: "qsub", CheckSubmitCommand: checkNotSlurmQsub}
	}
	slurm := func() *gridSpec {
		return &gridSpec{Name: "Slurm", SubmitCommand: "sbatch"}
	}

	tests := []struct {
		name    string
		spec    func() *gridSpec
		setup   func(t *wrapt.T, dir string) string // returns PATH
		wantErr string
	}{
		{
			name:    "sge without qsub",
			spec:    sge,
			setup:   func(_ *wrapt.T, dir string) string { return dir },
			wantErr: "sge mode requires qsub, which was not found in PATH",
		},
		{
			name:    "slurm without sbatch",
			spec:    slurm,
			setup:   func(_ *wrapt.T, dir string) string { return dir },
			wantErr: "slurm mode requires sbatch, which was not found in PATH",
		},
		{
			name: "sge with qsub",
			spec: sge,
			setup: func(t *wrapt.T, dir string) string {
				writeExecutable(t, filepath.Join(dir, "sge", "qsub"))
				writeExecutable(t, filepath.Join(dir, "other", "sbatch"))

				return filepath.Join(dir, "sge") + string(os.PathListSeparator) + filepath.Join(dir, "other")
			},
		},
		{
			name: "slurm with sbatch",
			spec: slurm,
			setup: func(t *wrapt.T, dir string) string {
				writeExecutable(t, filepath.Join(dir, "sbatch"))

				return dir
			},
		},
		{
			name: "sge with Slurm's qsub",
			spec: sge,
			setup: func(t *wrapt.T, dir string) string {
				writeExecutable(t, filepath.Join(dir, "qsub"))
				writeExecutable(t, filepath.Join(dir, "sbatch"))

				return dir
			},
			wantErr: "appears to be Slurm's qsub wrapper",
		},
		{
			name: "sge with a link to Slurm's qsub",
			spec: sge,
			setup: func(t *wrapt.T, dir string) string {
				writeExecutable(t, filepath.Join(dir, "slurm", "qsub"))
				writeExecutable(t, filepath.Join(dir, "slurm", "sbatch"))
				t.R.NoError(os.MkdirAll(filepath.Join(dir, "bin"), 0o755))
				t.R.NoError(os.Symlink(filepath.Join(dir, "slurm", "qsub"), filepath.Join(dir, "bin", "qsub")))

				return filepath.Join(dir, "bin")
			},
			wantErr: "appears to be Slurm's qsub wrapper",
		},
	}

	for _, test := range tests {
		tt.Run(utils.AddTestId(test.name, id), func(tt *testing.T) {
			t := wrapt.WrapT(tt)

			tt.Setenv("PATH", test.setup(t, t.TempDir()))

			err := test.spec().checkSubmitCommand()
			if test.wantErr == "" {
				t.R.NoError(err)
			} else {
				t.R.Error(err)
				t.A.Contains(err.Error(), test.wantErr)
			}
		})
	}
}
