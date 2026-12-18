package gofind

import (
	"os"
	"path/filepath"
)

type FindConfig struct {
	XFindPath               string
	FileTypesPath           string
	FindOptionsPath         string
	DefaultFindSettingsPath string
	Version                 string
}

func NewFindConfig() *FindConfig {
	home := os.Getenv("HOME")
	xFindConfigDir := os.Getenv("XFIND_CONFIG_DIR")
	if xFindConfigDir == "" {
		defaultConfigDir := os.Getenv("XDG_CONFIG_HOME")
		if defaultConfigDir == "" {
			defaultConfigDir = filepath.Join(home, ".config")
		}
		xFindConfigDir = filepath.Join(defaultConfigDir, "xfind")
	}
	xFindPath := os.Getenv("XFIND_PATH")
	if xFindPath == "" {
		xFindPath = filepath.Join(home, "src", "xfind")
	}
	sharedPath := filepath.Join(xFindPath, "shared")
	defaultFindSettingsPath := filepath.Join(xFindConfigDir, "settings.json")

	return &FindConfig{
		xFindPath,
		filepath.Join(sharedPath, "filetypes.json"),
		filepath.Join(sharedPath, "findoptions.json"),
		defaultFindSettingsPath,
		"0.1.0",
	}
}
