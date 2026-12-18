namespace FsFindLib
open System
open System.IO

type FindConfig() =
    let getXFindConfigDir () =
        let xFindConfigDir = Environment.GetEnvironmentVariable("XFIND_CONFIG_DIR")
        if String.IsNullOrEmpty(xFindConfigDir) then
            let defaultConfigDir = Environment.GetEnvironmentVariable("XDG_CONFIG_HOME")
            if String.IsNullOrEmpty(defaultConfigDir) then
                Path.Join(FileUtil.GetHomePath(), ".config", "xfind")
            else
                Path.Join(defaultConfigDir, "xfind")
        else
            xFindConfigDir

    member val FileTypesPath : string = "FsFindLib.Resources.filetypes.json" with get, set
    member val FindOptionsPath : string = "FsFindLib.Resources.findoptions.json" with get, set
    member val DefaultFindSettingsPath : string = Path.Join(getXFindConfigDir(), "settings.json") with get, set
