package groovyfind

import groovy.transform.CompileStatic

import java.nio.file.Paths

@CompileStatic
class FindConfig {
    static final String DEFAULT_FILE_TYPES_PATH = "/filetypes.json"
    static final String DEFAULT_FIND_OPTIONS_PATH = "/findoptions.json"

    final String fileTypesPath
    final String findOptionsPath
    final String defaultFindSettingsPath

    FindConfig() {
        this.fileTypesPath = DEFAULT_FILE_TYPES_PATH
        this.findOptionsPath = DEFAULT_FIND_OPTIONS_PATH
        var xFindConfigDir = getXFindConfigDir()
        this.defaultFindSettingsPath = Paths.get(xFindConfigDir, "settings.json").toString()
    }

    static String getXFindConfigDir() {
        var xfindConfigDir = System.getenv("XFIND_CONFIG_DIR")
        if (xfindConfigDir == null || xfindConfigDir.isEmpty()) {
            var defaultConfigDir = System.getenv("XDG_CONFIG_HOME")
            if (defaultConfigDir == null || defaultConfigDir.isEmpty()) {
                defaultConfigDir = Paths.get(System.getProperty("user.home"), ".config").toString()
            }
            xfindConfigDir = Paths.get(defaultConfigDir, "xfind").toString()
        }
        return xfindConfigDir
    }
}
