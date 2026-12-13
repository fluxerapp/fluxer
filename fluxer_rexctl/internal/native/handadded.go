// SPDX-License-Identifier: AGPL-3.0-or-later

package native

import (
	"errors"
	"fmt"
	"maps"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

var writtenByRexctl = []string{
	sizingSourceEnv, backupOnUpgradeEnv, installMethodEnv, upgradeCommandEnv,
	loopbackEnv, edgeModeEnv, edgeBindEnv, edgeListenEnv, stack.SettingsLoadedVar,
}

func (s *Stack) writtenBefore(set *stack.Set, name string) bool {
	st := s.Inst.State
	switch {
	case slices.Contains(writtenByRexctl, name), strings.HasPrefix(name, workerPrefix):
		return true
	case slices.Contains(fluxerdSecrets(), name):
		return true
	}
	if _, ok := st.Secrets[name]; ok {
		return true
	}
	if st.EnvKeys != nil {
		return slices.Contains(st.EnvKeys, name)
	}
	return slices.Contains(set.Vars, name)
}

func (s *Stack) KeepAdded(set *stack.Set, file string, data []byte, warn func(msg, fix string)) error {
	if len(data) == 0 {
		return nil
	}
	found, err := envfile.ParseRaw(file, data)
	if err != nil {
		return &ui.ExitError{Code: ui.ExitRefused, Err: err,
			Msg: fmt.Sprintf("rexctl can't read %s, so it would lose what you added to it.", file),
			Fix: ui.Sentence(err.Error()) + " Fix that line, then run this again."}
	}
	env, _, err := s.Environment(set)
	if err != nil {
		return err
	}
	st := s.Inst.State
	vars := settings.WithHeld(set.Vars, st.Settings)
	for _, name := range slices.Sorted(maps.Keys(found)) {
		value := found[name]
		if _, ok := env[name]; ok || value == "" || s.writtenBefore(set, name) {
			continue
		}
		k, err := settings.Lookup(set, vars, name, nil)
		var se *settings.Error
		switch {
		case err == nil && k.Kind != settings.Raw:
			warn(fmt.Sprintf("%s in %s is set through %s, so rexctl didn't keep it.", name, file, k.Name),
				fmt.Sprintf("Run rexctl config set %s with the value.", k.Name))
			continue
		case err == nil && k.Validate != nil && k.Validate(value) != nil:
			warn(fmt.Sprintf("%s in %s isn't valid, so rexctl didn't keep it. %s", name, file, ui.Sentence(k.Validate(value).Error())),
				fmt.Sprintf("Run rexctl config set %s with a valid value.", name))
			continue
		case errors.As(err, &se) && se.Use != "":
			warn(fmt.Sprintf("%s in %s is set through %s, so rexctl didn't keep it.", name, file, se.Use),
				fmt.Sprintf("Run rexctl config set %s with the value.", se.Use))
			continue
		case err != nil && !errors.As(err, &se):
			return err
		}
		st.Settings[name] = value
		warn(fmt.Sprintf("rexctl keeps %s from %s as a setting of its own.", name, file),
			fmt.Sprintf("rexctl config get %s shows it, and rexctl config unset %s removes it.", name, name))
		if near := settings.Nearest(set, name); near != "" {
			warn(fmt.Sprintf("%s in %s looks like a typo of %s, and Fluxer may not read it.", name, file, near),
				fmt.Sprintf("If you meant %s, run rexctl config unset %s and rexctl config set %s with the value.", near, name, near))
		}
	}
	return nil
}
