package scalafind

import java.nio.file.Paths

class FindConfig {
  val fileTypesPath: String = "/filetypes.json"
  val findOptionsPath: String = "/findoptions.json"
  private def defaultXFindConfigDir: String = {
    val xdgConfigHome = System.getenv("XDG_CONFIG_HOME")
    val defaultConfigDir: String = {
      if (xdgConfigHome != null && xdgConfigHome.nonEmpty) {
        xdgConfigHome
      } else {
        Paths.get(System.getProperty("user.home"), ".config").toString
      }
    }
    Paths.get(defaultConfigDir, "xfind").toString
  }
  val xFindConfigDir: String = {
    val xfindConfigDir = System.getenv("XFIND_CONFIG_DIR")
    if (xfindConfigDir != null && xfindConfigDir.nonEmpty) {
      xfindConfigDir
    } else {
      defaultXFindConfigDir
    }
  }
  val defaultFindSettingsPath: String = Paths.get(xFindConfigDir, "settings.json").toString
}
