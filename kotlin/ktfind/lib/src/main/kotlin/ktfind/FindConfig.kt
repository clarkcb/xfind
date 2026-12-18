package ktfind

import java.nio.file.Paths

open class FindConfig {
    val fileTypesPath: String
    val findOptionsPath: String
    val defaultFindSettingsPath: String

    init {
        fileTypesPath = "/filetypes.json"
        findOptionsPath = "/findoptions.json"
        val xFindConfigDir = getXFindConfigDir()
        defaultFindSettingsPath = Paths.get(xFindConfigDir, "settings.json").toString()
    }

    fun getXFindConfigDir(): String {
        var xFindConfigDir = System.getenv("XFIND_CONFIG_DIR")
        if (xFindConfigDir == null || xFindConfigDir.isEmpty()) {
            var defaultConfigDir = System.getenv("XDG_CONFIG_HOME")
            if (defaultConfigDir == null || defaultConfigDir.isEmpty()) {
                defaultConfigDir = Paths.get(System.getProperty("user.home"), ".config").toString()
            }
            xFindConfigDir = Paths.get(defaultConfigDir, "xfind").toString()
        }
        return xFindConfigDir
    }
}
