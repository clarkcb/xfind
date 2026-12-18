import 'dart:io' show Platform;

import 'package:dartfind/src/find_exception.dart';

class FindConfig {
  String xFindConfigDir = "";
  String xFindPath = "";
  String fileTypesPath = "";
  String findOptionsPath = "";
  String defaultFindSettingsPath = "";

  static String getXFindConfigDir() {
    final xFindConfigDir = Platform.environment['XFIND_CONFIG_DIR'];
    if (xFindConfigDir != null && xFindConfigDir.isNotEmpty) {
      return xFindConfigDir;
    }
    final xdgConfigHome = Platform.environment['XDG_CONFIG_HOME'];
    if (xdgConfigHome != null && xdgConfigHome.isNotEmpty) {
      return '$xdgConfigHome/xfind';
    } else if (Platform.environment.containsKey('HOME')) {
      return '${Platform.environment['HOME']!}/.config/xfind';
    }
    throw FindException('xFindConfigDir not found');
  }

  static String getXFindPath() {
    if (Platform.environment.containsKey('XFIND_PATH')) {
      return Platform.environment['XFIND_PATH']!;
    } else if (Platform.environment.containsKey('HOME')) {
      return '${Platform.environment['HOME']!}/src/xfind';
    }
    throw FindException('xFindPath not found');
  }

  FindConfig() {
    xFindPath = getXFindPath();
    var sharedPath = '$xFindPath/shared';
    fileTypesPath = '$sharedPath/filetypes.json';
    findOptionsPath = '$sharedPath/findoptions.json';
    defaultFindSettingsPath = '${getXFindConfigDir()}/settings.json';
  }
}
