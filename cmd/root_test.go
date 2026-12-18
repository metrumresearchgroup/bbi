package cmd

import (
	"testing"

	"github.com/metrumresearchgroup/bbi/utils"

	"github.com/metrumresearchgroup/wrapt"
	"github.com/spf13/cobra"
)

func TestNoArgsButSubcommands(tt *testing.T) {
	tests := []struct {
		name    string
		cmd     func() *cobra.Command
		args    []string
		wantErr string
		suggest string
	}{
		{name: "nonmem without args", cmd: NewNonmemCmd},
		{name: "run without args", cmd: NewRunCmd},
		{
			name:    "unknown mode",
			cmd:     NewRunCmd,
			args:    []string{"foo", "run001.mod"},
			wantErr: `unknown command "foo" for "run"`,
		},
		{
			name:    "misspelled mode",
			cmd:     NewRunCmd,
			args:    []string{"lcoal", "run001.mod"},
			wantErr: `unknown command "lcoal" for "run"`,
			suggest: "local",
		},
		{
			name:    "unknown nonmem subcommand",
			cmd:     NewNonmemCmd,
			args:    []string{"sumary", "run001"},
			wantErr: `unknown command "sumary" for "nonmem"`,
			suggest: "summary",
		},
	}

	id := "UNIT-CMD-007"
	for _, test := range tests {
		tt.Run(utils.AddTestId(test.name, id), func(tt *testing.T) {
			t := wrapt.WrapT(tt)

			err := test.cmd().ValidateArgs(test.args)
			if test.wantErr == "" {
				t.R.NoError(err)

				return
			}

			t.R.Error(err)
			t.A.Contains(err.Error(), test.wantErr)
			if test.suggest == "" {
				t.A.NotContains(err.Error(), "Did you mean")
			} else {
				t.A.Contains(err.Error(), "Did you mean this?\n\t"+test.suggest+"\n")
			}
		})
	}
}
