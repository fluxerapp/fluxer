// SPDX-License-Identifier: AGPL-3.0-or-later

package host

import (
	"bufio"
	"bytes"
	"cmp"
	"context"
	"fmt"
	"hash/fnv"
	"os"
	"os/user"
	"path/filepath"
	"runtime"
	"strconv"
	"strings"
	"time"
)

type Scheduler string

const (
	Systemd Scheduler = "systemd"
	Cron    Scheduler = "cron"
)

const (
	cronDir           = "/etc/cron.d"
	cronPath          = "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
	cronExitPrefix    = "rexctl exited with "
	systemdTimeLayout = "Mon 2006-01-02 15:04:05 MST"
)

const UpgradeWindow = 30 * time.Minute

const SelfOnlyFlag = "rexctl-only"

const (
	backupFull = "full"
	backupOff  = "off"
)

const FullBackupMonthly = "monthly"

const fullBackupLead = 3 * 60

const fullBackupLog = "full-backup.log"

const (
	minutesPerDay  = 24 * 60
	minutesPerWeek = 7 * minutesPerDay
)

func UpgradeScheduler() Scheduler {
	if BootUnitSupported() {
		return Systemd
	}
	if runtime.GOOS != "linux" {
		return ""
	}
	if info, err := os.Stat(cronDir); err == nil && info.IsDir() {
		return Cron
	}
	return ""
}

type AutoUpgrade struct {
	Scheduler  Scheduler
	Project    string
	Unit       string
	Domain     string
	Dir        string
	Binary     string
	Podman     bool
	Rootless   bool
	At         string
	Day        string
	FullBackup string
	Log        string
}

type AutoUpgradeState struct {
	On            bool
	At            string
	Day           string
	Backup        string
	FullBackup    string
	FullBackupRan bool
	FullBackupAt  string
	Next          string
	Last          string
	Ran           bool
	ExitCode      int
	Running       bool
	OtherDir      string
}

func (a AutoUpgrade) name() string { return a.Project + "-upgrade" }

func (a AutoUpgrade) ServiceName() string { return a.name() + ".service" }

func (a AutoUpgrade) TimerName() string { return a.name() + ".timer" }

func (a AutoUpgrade) backupName() string { return a.Project + "-backup" }

func (a AutoUpgrade) BackupServiceName() string { return a.backupName() + ".service" }

func (a AutoUpgrade) BackupTimerName() string { return a.backupName() + ".timer" }

func (a AutoUpgrade) Scopes() []AutoUpgrade {
	if a.Scheduler != Systemd {
		return []AutoUpgrade{a}
	}
	other := a
	other.Rootless = !a.Rootless
	return []AutoUpgrade{a, other}
}

func (a AutoUpgrade) SameFiles(b AutoUpgrade) bool {
	return a.Scheduler == b.Scheduler && a.Project == b.Project && (a.Scheduler != Systemd || a.Rootless == b.Rootless)
}

func (a AutoUpgrade) BackupLog() string { return filepath.Join(filepath.Dir(a.Log), fullBackupLog) }

func (a AutoUpgrade) BackupPaths() ([]string, error) {
	if a.Scheduler == Cron {
		return []string{filepath.Join(cronDir, a.backupName())}, nil
	}
	dir, err := unitDir(a.Rootless)
	if err != nil {
		return nil, err
	}
	return []string{filepath.Join(dir, a.BackupServiceName()), filepath.Join(dir, a.BackupTimerName())}, nil
}

func (a AutoUpgrade) Paths() ([]string, error) {
	if a.Scheduler == Cron {
		return []string{filepath.Join(cronDir, a.name())}, nil
	}
	dir, err := unitDir(a.Rootless)
	if err != nil {
		return nil, err
	}
	return []string{filepath.Join(dir, a.ServiceName()), filepath.Join(dir, a.TimerName())}, nil
}

func (a AutoUpgrade) runAs() string {
	if a.Rootless {
		if u, err := user.Current(); err == nil {
			return u.Username
		}
		return strconv.Itoa(os.Geteuid())
	}
	if a.Podman {
		return ""
	}
	return dirOwner(a.Dir)
}

type slot struct {
	day, hour, minute int
}

type Time struct {
	Day string
	At  string
}

func Times(at string) []Time {
	var out []Time
	for _, part := range strings.Split(at, ",") {
		f := strings.Fields(part)
		switch len(f) {
		case 1:
			out = append(out, Time{At: f[0]})
		case 2:
			out = append(out, Time{Day: f[0], At: f[1]})
		}
	}
	return out
}

func joinSlots(slots []slot) (string, string) {
	if len(slots) == 0 {
		return "", ""
	}
	day := dayName(slots[0].day)
	parts := make([]string, 0, len(slots))
	for _, s := range slots {
		at := fmt.Sprintf("%02d:%02d", s.hour, s.minute)
		if s.day != slots[0].day {
			at = dayName(s.day) + " " + at
		}
		parts = append(parts, at)
	}
	return day, strings.Join(parts, ",")
}

func parseClock(at string) (int, int, error) {
	t, err := time.Parse("15:04", at)
	if err != nil {
		return 0, 0, fmt.Errorf("host: %q is not a time of day", at)
	}
	return t.Hour(), t.Minute(), nil
}

func (a AutoUpgrade) clocks() ([][2]int, error) {
	times := Times(a.At)
	if len(times) == 0 {
		return nil, fmt.Errorf("host: %q is not a time of day", a.At)
	}
	out := make([][2]int, 0, len(times))
	for _, t := range times {
		hour, minute, err := parseClock(t.At)
		if err != nil {
			return nil, err
		}
		out = append(out, [2]int{hour, minute})
	}
	return out, nil
}

func (a AutoUpgrade) weekday() (int, error) {
	if a.Day == "" {
		return -1, nil
	}
	if d, ok := Weekday(a.Day); ok {
		return d, nil
	}
	return 0, fmt.Errorf("host: %q is not a day of the week", a.Day)
}

func (a AutoUpgrade) starts() ([]slot, error) {
	clocks, err := a.clocks()
	if err != nil {
		return nil, err
	}
	day, err := a.weekday()
	if err != nil {
		return nil, err
	}
	out := make([]slot, 0, len(clocks))
	for _, c := range clocks {
		hour, minute := c[0], c[1]
		if a.Scheduler != Cron {
			out = append(out, slot{day, hour, minute})
			continue
		}
		offset := a.cronOffset()
		if day < 0 {
			m := (hour*60 + minute + offset) % minutesPerDay
			out = append(out, slot{day, m / 60, m % 60})
			continue
		}
		m := (day*minutesPerDay + hour*60 + minute + offset) % minutesPerWeek
		out = append(out, slot{m / minutesPerDay, m % minutesPerDay / 60, m % 60})
	}
	return out, nil
}

func (a AutoUpgrade) cronOffset() int {
	h := fnv.New32a()
	h.Write([]byte(a.Domain + "\x00" + a.Project + "\x00" + a.Dir))
	return int(h.Sum32() % uint32(UpgradeWindow.Minutes()))
}

func (a AutoUpgrade) Requested(day, at string) (string, string) {
	if a.Scheduler != Cron {
		return day, at
	}
	d, weekly := Weekday(day)
	var slots []slot
	for _, t := range Times(at) {
		hour, minute, err := parseClock(t.At)
		if err != nil {
			return day, at
		}
		m := hour*60 + minute - a.cronOffset()
		if !weekly {
			m = (m + minutesPerDay) % minutesPerDay
			slots = append(slots, slot{-1, m / 60, m % 60})
			continue
		}
		own := d
		if t.Day != "" {
			if od, ok := Weekday(t.Day); ok {
				own = od
			}
		}
		m = (own*minutesPerDay + m + minutesPerWeek) % minutesPerWeek
		slots = append(slots, slot{m / minutesPerDay, m % minutesPerDay / 60, m % 60})
	}
	return joinSlots(slots)
}

func (a AutoUpgrade) Start() (string, string, error) {
	slots, err := a.starts()
	if err != nil {
		return "", "", err
	}
	day, at := joinSlots(slots)
	return day, at, nil
}

func Weekday(s string) (int, bool) {
	s = strings.ToLower(strings.TrimSpace(s))
	for d := time.Sunday; d <= time.Saturday; d++ {
		full := strings.ToLower(d.String())
		if s != "" && (s == full || s == full[:3]) {
			return int(d), true
		}
	}
	return 0, false
}

func dayName(day int) string {
	if day < 0 || day > 6 {
		return ""
	}
	return time.Weekday(day).String()[:3]
}

func DayLong(day string) string {
	d, ok := Weekday(day)
	if !ok {
		return ""
	}
	return time.Weekday(d).String()
}

func every(day int) string {
	if day < 0 {
		return "every day"
	}
	return "every " + time.Weekday(day).String()
}

func (a AutoUpgrade) upgradeArgs() string {
	return "upgrade --yes"
}

func (a AutoUpgrade) service(runAs string) string {
	after := []string{cmp.Or(a.Unit, a.Project+".service")}
	if a.FullBackup != "" {
		after = append(after, a.BackupServiceName())
	}
	var b strings.Builder
	b.WriteString("[Unit]\n")
	fmt.Fprintf(&b, "Description=Upgrade Fluxer in %s\n", strings.ReplaceAll(a.Dir, "%", "%%"))
	if !a.Rootless {
		after = append([]string{"network-online.target"}, after...)
		b.WriteString("Wants=network-online.target\n")
	}
	fmt.Fprintf(&b, "After=%s\n", strings.Join(after, " "))
	b.WriteString("\n[Service]\n")
	b.WriteString("Type=oneshot\n")
	if runAs != "" {
		fmt.Fprintf(&b, "User=%s\n", runAs)
	}
	if runAs != "" && !a.Rootless {
		fmt.Fprintf(&b, "ExecStartPre=-+%s upgrade --%s --quiet --dir %s\n", systemdQuote(a.Binary), SelfOnlyFlag, systemdQuote(a.Dir))
	}
	fmt.Fprintf(&b, "ExecStart=%s %s --dir %s\n", systemdQuote(a.Binary), a.upgradeArgs(), systemdQuote(a.Dir))
	if runAs != "" {
		fmt.Fprintf(&b, "ExecStopPost=-+/usr/bin/install -D -m 0755 %s %s\n", systemdQuote(a.Binary), LibexecBinary)
	}
	return b.String()
}

func (a AutoUpgrade) timer(slots []slot) string {
	var b strings.Builder
	b.WriteString("[Unit]\n")
	fmt.Fprintf(&b, "Description=Upgrade Fluxer in %s %s\n", strings.ReplaceAll(a.Dir, "%", "%%"), every(slots[0].day))
	b.WriteString("\n[Timer]\n")
	for _, s := range slots {
		b.WriteString("OnCalendar=")
		if s.day >= 0 {
			b.WriteString(dayName(s.day) + " ")
		}
		fmt.Fprintf(&b, "*-*-* %02d:%02d:00\n", s.hour, s.minute)
	}
	fmt.Fprintf(&b, "RandomizedDelaySec=%dmin\n", int(UpgradeWindow.Minutes()))
	b.WriteString("Persistent=true\n")
	b.WriteString("\n[Install]\n")
	b.WriteString("WantedBy=timers.target\n")
	return b.String()
}

func (a AutoUpgrade) cron(slots []slot, runAs string) string {
	if runAs == "" {
		runAs = "root"
	}
	log := cronQuote(a.Log)
	var b strings.Builder
	b.WriteString("SHELL=/bin/sh\n")
	fmt.Fprintf(&b, "PATH=%s\n", cronPath)
	for _, s := range slots {
		dow := "*"
		if s.day >= 0 {
			dow = strconv.Itoa(s.day)
		}
		fmt.Fprintf(&b, "%d %d * * %s %s %s %s --dir %s >%s 2>&1; echo \"%s$?\" >>%s\n", s.minute, s.hour, dow, runAs, cronQuote(a.Binary), a.upgradeArgs(), cronQuote(a.Dir), log, cronExitPrefix, log)
	}
	return b.String()
}

func (a AutoUpgrade) BackupStart() (string, error) {
	clocks, err := a.clocks()
	if err != nil {
		return "", err
	}
	first := minutesPerDay
	for _, c := range clocks {
		first = min(first, c[0]*60+c[1])
	}
	m := (first + minutesPerDay - fullBackupLead) % minutesPerDay
	return fmt.Sprintf("%02d:%02d", m/60, m%60), nil
}

func (a AutoUpgrade) backupService(runAs string) string {
	var b strings.Builder
	b.WriteString("[Unit]\n")
	fmt.Fprintf(&b, "Description=Back up Fluxer in %s\n", strings.ReplaceAll(a.Dir, "%", "%%"))
	fmt.Fprintf(&b, "After=%s.service\n", a.Project)
	b.WriteString("\n[Service]\n")
	b.WriteString("Type=oneshot\n")
	if runAs != "" {
		fmt.Fprintf(&b, "User=%s\n", runAs)
	}
	fmt.Fprintf(&b, "ExecStart=%s backup --dir %s\n", systemdQuote(a.Binary), systemdQuote(a.Dir))
	return b.String()
}

func (a AutoUpgrade) backupTimer(at string) string {
	var b strings.Builder
	b.WriteString("[Unit]\n")
	fmt.Fprintf(&b, "Description=Back up Fluxer in %s once a month\n", strings.ReplaceAll(a.Dir, "%", "%%"))
	b.WriteString("\n[Timer]\n")
	fmt.Fprintf(&b, "OnCalendar=*-*-01 %s:00\n", at)
	b.WriteString("Persistent=true\n")
	b.WriteString("\n[Install]\n")
	b.WriteString("WantedBy=timers.target\n")
	return b.String()
}

func (a AutoUpgrade) backupCron(at, runAs string) string {
	if runAs == "" {
		runAs = "root"
	}
	hour, minute, _ := parseClock(at)
	log := cronQuote(a.BackupLog())
	var b strings.Builder
	b.WriteString("SHELL=/bin/sh\n")
	fmt.Fprintf(&b, "PATH=%s\n", cronPath)
	fmt.Fprintf(&b, "%d %d 1 * * %s %s backup --dir %s >%s 2>&1; echo \"%s$?\" >>%s\n", minute, hour, runAs, cronQuote(a.Binary), cronQuote(a.Dir), log, cronExitPrefix, log)
	return b.String()
}

func (a AutoUpgrade) backupFiles() ([][]byte, error) {
	at, err := a.BackupStart()
	if err != nil {
		return nil, err
	}
	runAs := a.runAs()
	switch a.Scheduler {
	case Systemd:
		if a.Rootless {
			runAs = ""
		}
		return [][]byte{[]byte(a.backupService(runAs)), []byte(a.backupTimer(at))}, nil
	case Cron:
		return [][]byte{[]byte(a.backupCron(at, runAs))}, nil
	}
	return nil, fmt.Errorf("host: no scheduler for automatic upgrades")
}

func cronQuote(s string) string {
	s = "'" + strings.ReplaceAll(s, "'", `'\''`) + "'"
	return strings.ReplaceAll(s, "%", `\%`)
}

func (a AutoUpgrade) files() ([][]byte, error) {
	if !filepath.IsAbs(a.Binary) || !filepath.IsAbs(a.Dir) {
		return nil, fmt.Errorf("host: automatic upgrades need absolute paths, got %q and %q", a.Binary, a.Dir)
	}
	slots, err := a.starts()
	if err != nil {
		return nil, err
	}
	runAs := a.runAs()
	switch a.Scheduler {
	case Systemd:
		if a.Rootless {
			runAs = ""
		}
		return [][]byte{[]byte(a.service(runAs)), []byte(a.timer(slots))}, nil
	case Cron:
		if !filepath.IsAbs(a.Log) {
			return nil, fmt.Errorf("host: automatic upgrades need an absolute log path, got %q", a.Log)
		}
		return [][]byte{[]byte(a.cron(slots, runAs))}, nil
	}
	return nil, fmt.Errorf("host: no scheduler for automatic upgrades")
}

func InstallAutoUpgrade(ctx context.Context, a AutoUpgrade) error {
	data, err := a.files()
	if err != nil {
		return err
	}
	paths, err := a.Paths()
	if err != nil {
		return err
	}
	if err := installUnits(ctx, a, paths, data, a.TimerName()); err != nil {
		return err
	}
	backupPaths, err := a.BackupPaths()
	if err != nil {
		return err
	}
	if a.FullBackup == "" {
		if _, err := removeUnits(ctx, a, backupPaths, a.BackupTimerName()); err != nil {
			return err
		}
	} else {
		backupData, err := a.backupFiles()
		if err != nil {
			return err
		}
		if err := installUnits(ctx, a, backupPaths, backupData, a.BackupTimerName()); err != nil {
			return err
		}
	}
	if a.Scheduler == Systemd && a.Rootless && !lingering(ctx) {
		if step, ok := lingerStep(); ok {
			return step.Run(ctx)
		}
	}
	return nil
}

func installUnits(ctx context.Context, a AutoUpgrade, paths []string, data [][]byte, timer string) error {
	userScope := a.Scheduler == Systemd && a.Rootless
	if a.Scheduler == Systemd && unitsReadOnly(a.Rootless) {
		return ErrReadOnlyUnits
	}
	changed := false
	for i, p := range paths {
		c, err := writeHostFile(ctx, userScope, p, data[i])
		if err != nil {
			return err
		}
		changed = changed || c
	}
	if a.Scheduler != Systemd {
		return nil
	}
	if changed {
		if err := systemctlRun(ctx, a.Rootless, "daemon-reload"); err != nil {
			return err
		}
	}
	if !unitIs(ctx, a.Rootless, timer, "enabled") {
		if err := systemctlRun(ctx, a.Rootless, "enable", timer); err != nil {
			return err
		}
	}
	if changed || !unitIs(ctx, a.Rootless, timer, "active") {
		if changed {
			_ = systemctlRun(ctx, a.Rootless, "stop", timer)
			_ = systemctlRun(ctx, a.Rootless, "clean", "--what=state", timer)
		}
		if err := systemctlRun(ctx, a.Rootless, "restart", timer); err != nil {
			return err
		}
	}
	return nil
}

func RemoveAutoUpgrade(ctx context.Context, a AutoUpgrade) (bool, error) {
	paths, err := a.Paths()
	if err != nil {
		return false, err
	}
	backupPaths, err := a.BackupPaths()
	if err != nil {
		return false, err
	}
	removed, err := removeUnits(ctx, a, paths, a.TimerName())
	if err != nil {
		return false, err
	}
	removedBackup, err := removeUnits(ctx, a, backupPaths, a.BackupTimerName())
	return removed || removedBackup, err
}

func removeUnits(ctx context.Context, a AutoUpgrade, paths []string, timer string) (bool, error) {
	found := present(paths)
	if len(found) == 0 {
		return false, nil
	}
	if a.Scheduler == Cron {
		return true, removeHostFiles(ctx, false, found...)
	}
	if unitsReadOnly(a.Rootless) {
		return false, ErrReadOnlyUnits
	}
	if unitIs(ctx, a.Rootless, timer, "enabled") || unitIs(ctx, a.Rootless, timer, "active") {
		if err := systemctlRun(ctx, a.Rootless, "disable", "--now", timer); err != nil {
			return false, err
		}
	}
	if err := removeHostFiles(ctx, a.Rootless, found...); err != nil {
		return false, err
	}
	return true, systemctlRun(ctx, a.Rootless, "daemon-reload")
}

func CheckAutoUpgrade(ctx context.Context, a AutoUpgrade, now time.Time) (AutoUpgradeState, error) {
	paths, err := a.Paths()
	if err != nil {
		return AutoUpgradeState{}, err
	}
	data, err := os.ReadFile(paths[len(paths)-1])
	if os.IsNotExist(err) {
		return AutoUpgradeState{}, nil
	}
	if err != nil {
		return AutoUpgradeState{}, err
	}
	s := AutoUpgradeState{On: true}
	var backupSince time.Time
	if backupPaths, err := a.BackupPaths(); err == nil {
		if data, err := os.ReadFile(backupPaths[len(backupPaths)-1]); err == nil {
			s.FullBackup = FullBackupMonthly
			if info, err := os.Stat(backupPaths[len(backupPaths)-1]); err == nil {
				backupSince = info.ModTime()
			}
			if a.Scheduler == Cron {
				_, s.FullBackupAt = cronSchedule(data)
			} else {
				s.FullBackupAt = backupTimerAt(data)
			}
		}
	}
	if a.Scheduler == Cron {
		s.Day, s.At = cronSchedule(data)
		s.Backup = serviceBackup(data)
		s.OtherDir = otherDir(data, a.Dir)
		if next, ok := nextRunOf(now, s.Day, s.At); ok {
			s.Next = next.Format(systemdTimeLayout)
		}
		if info, err := os.Stat(a.Log); err == nil {
			s.Last = info.ModTime().Format(systemdTimeLayout)
			s.Ran, s.ExitCode = cronExit(a.Log)
		}
		if s.FullBackup != "" {
			_, err := os.Stat(a.BackupLog())
			s.FullBackupRan = err == nil
		}
		return s, nil
	}
	s.Day, s.At = timerSchedule(data)
	s.Backup = backupFull
	if service, err := os.ReadFile(paths[0]); err == nil {
		s.Backup = serviceBackup(service)
		s.OtherDir = otherDir(service, a.Dir)
	}
	t := systemctlShow(ctx, a.Rootless, a.TimerName(), "NextElapseUSecRealtime", "LastTriggerUSec")
	s.Next, s.Last = t["NextElapseUSecRealtime"], t["LastTriggerUSec"]
	svc := systemctlShow(ctx, a.Rootless, a.ServiceName(), "ActiveState", "ExecMainExitTimestamp", "ExecMainStatus")
	s.Running = svc["ActiveState"] == "activating"
	if svc["ExecMainExitTimestamp"] != "" {
		s.Ran = true
		s.ExitCode, _ = strconv.Atoi(svc["ExecMainStatus"])
	}
	if s.FullBackup != "" {
		service := systemctlShow(ctx, a.Rootless, a.BackupServiceName(), "ExecMainExitTimestamp")
		s.FullBackupRan = service["ExecMainExitTimestamp"] != "" || monthlyRunPassed(backupSince, now, s.FullBackupAt)
	}
	return s, nil
}

func monthlyRunPassed(since, now time.Time, at string) bool {
	t, err := time.Parse("15:04", at)
	if err != nil || since.IsZero() {
		return false
	}
	last := time.Date(now.Year(), now.Month(), 1, t.Hour(), t.Minute(), 0, 0, now.Location())
	if last.After(now) {
		last = last.AddDate(0, -1, 0)
	}
	return last.After(since)
}

func systemctlShow(ctx context.Context, rootless bool, unit string, props ...string) map[string]string {
	args := []string{"show", unit}
	for _, p := range props {
		args = append(args, "-p", p)
	}
	out, _ := systemctlOutput(ctx, rootless, args...)
	return parseShow(out)
}

func parseShow(out []byte) map[string]string {
	m := map[string]string{}
	s := bufio.NewScanner(bytes.NewReader(out))
	for s.Scan() {
		k, v, ok := strings.Cut(s.Text(), "=")
		if !ok {
			continue
		}
		v = strings.TrimSpace(v)
		if v == "n/a" || v == "0" && k != "ExecMainStatus" {
			v = ""
		}
		m[k] = v
	}
	return m
}

func timerSchedule(data []byte) (string, string) {
	var slots []slot
	for _, line := range strings.Split(string(data), "\n") {
		v, ok := strings.CutPrefix(line, "OnCalendar=")
		if !ok {
			continue
		}
		f := strings.Fields(v)
		day := -1
		if len(f) == 3 {
			d, ok := Weekday(f[0])
			if !ok {
				continue
			}
			day, f = d, f[1:]
		}
		if len(f) != 2 || f[0] != "*-*-*" || len(f[1]) < 5 {
			continue
		}
		if hour, minute, err := parseClock(f[1][:5]); err == nil {
			slots = append(slots, slot{day, hour, minute})
		}
	}
	return joinSlots(slots)
}

func backupTimerAt(data []byte) string {
	for _, line := range strings.Split(string(data), "\n") {
		v, ok := strings.CutPrefix(line, "OnCalendar=*-*-01 ")
		if ok && len(v) >= 5 {
			return v[:5]
		}
	}
	return ""
}

func cronSchedule(data []byte) (string, string) {
	var slots []slot
	for _, line := range strings.Split(string(data), "\n") {
		f := strings.Fields(line)
		if len(f) < 5 || strings.Contains(f[0], "=") {
			continue
		}
		minute, merr := strconv.Atoi(f[0])
		hour, herr := strconv.Atoi(f[1])
		if merr != nil || herr != nil {
			continue
		}
		day := -1
		if f[4] != "*" {
			d, err := strconv.Atoi(f[4])
			if err != nil || d < 0 || d > 7 {
				continue
			}
			day = d % 7
		}
		slots = append(slots, slot{day, hour, minute})
	}
	return joinSlots(slots)
}

func serviceBackup(data []byte) string {
	for _, line := range strings.Split(string(data), "\n") {
		f := strings.Fields(line)
		for i := range f {
			switch {
			case f[i] == "--no-backup":
				return backupOff
			case f[i] == "--backup" && i+1 < len(f):
				return f[i+1]
			}
		}
	}
	return backupFull
}

func otherDir(data []byte, dir string) string {
	got := unitDirArg(data)
	if got == "" || filepath.Clean(got) == filepath.Clean(dir) {
		return ""
	}
	return got
}

func unitDirArg(data []byte) string {
	for _, line := range strings.Split(string(data), "\n") {
		line = strings.TrimSpace(line)
		if strings.HasPrefix(line, "ExecStartPre=") || strings.HasPrefix(line, "ExecStopPost=") {
			continue
		}
		if _, rest, ok := strings.Cut(line, " --dir "); ok && rest != "" {
			return dirWord(rest)
		}
	}
	return ""
}

func dirWord(s string) string {
	cron := s[0] == '\''
	var b strings.Builder
	quote := byte(0)
	for i := 0; i < len(s); i++ {
		c := s[i]
		switch {
		case quote == '\'' && c == '\'':
			quote = 0
		case quote == '\'':
			b.WriteByte(c)
		case quote == '"' && c == '"':
			quote = 0
		case c == '\\' && i+1 < len(s):
			i++
			b.WriteByte(s[i])
		case quote == '"':
			b.WriteByte(c)
		case c == '"' || c == '\'':
			quote = c
		case c == ' ' || c == '\t' || c == '>':
			return unescapeDir(b.String(), cron)
		default:
			b.WriteByte(c)
		}
	}
	return unescapeDir(b.String(), cron)
}

func unescapeDir(s string, cron bool) string {
	if cron {
		return strings.ReplaceAll(s, `\%`, "%")
	}
	return strings.NewReplacer("%%", "%", "$$", "$").Replace(s)
}

func cronExit(log string) (bool, int) {
	data, err := os.ReadFile(log)
	if err != nil {
		return false, 0
	}
	lines := strings.Split(strings.TrimSpace(string(data)), "\n")
	v, ok := strings.CutPrefix(lines[len(lines)-1], cronExitPrefix)
	if !ok {
		return false, 0
	}
	code, err := strconv.Atoi(strings.TrimSpace(v))
	return err == nil, code
}

func nextRunOf(now time.Time, day, at string) (time.Time, bool) {
	var best time.Time
	for _, t := range Times(at) {
		hour, minute, err := parseClock(t.At)
		if err != nil {
			return time.Time{}, false
		}
		d := day
		if t.Day != "" {
			d = t.Day
		}
		if next := nextRun(now, d, hour, minute); best.IsZero() || next.Before(best) {
			best = next
		}
	}
	return best, !best.IsZero()
}

func nextRun(now time.Time, day string, hour, minute int) time.Time {
	want, weekly := Weekday(day)
	for i := 0; ; i++ {
		next := time.Date(now.Year(), now.Month(), now.Day()+i, hour, minute, 0, 0, now.Location())
		if next.After(now) && (!weekly || int(next.Weekday()) == want) {
			return next
		}
	}
}
