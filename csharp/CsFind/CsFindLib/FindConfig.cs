using System;
using System.IO;

namespace CsFindLib;

public class FindConfig
{
    public string FileTypesPath { get; private set; }
    public string FindOptionsPath { get; private set; }
    public string DefaultFindSettingsPath { get; private set; }

    public FindConfig()
    {
        FileTypesPath = "CsFindLib.Resources.filetypes.json";
        FindOptionsPath = "CsFindLib.Resources.findoptions.json";

        var xFindConfigDir = GetXFindConfigDir();
        DefaultFindSettingsPath = Path.Join(xFindConfigDir, "settings.json");
    }

    private static string GetXFindConfigDir()
    {
        var xFindConfigDir = Environment.GetEnvironmentVariable("XFIND_CONFIG_DIR");
        if (string.IsNullOrEmpty(xFindConfigDir))
        {
            var defaultConfigDir = Environment.GetEnvironmentVariable("XDG_CONFIG_HOME");
            if (string.IsNullOrEmpty(defaultConfigDir))
            {
                var homePath = FileUtil.GetHomePath();
                defaultConfigDir = Path.Join(homePath, ".config");
            }
            xFindConfigDir = Path.Join(defaultConfigDir, "xfind");
        }
        return xFindConfigDir;
    }
}