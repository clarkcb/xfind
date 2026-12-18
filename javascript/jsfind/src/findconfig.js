/*
 * findconfig.js
 *
 * Configuration values
 */

'use strict';

const path = require('path');

const isWin = /^win/.test(process.platform);

const HOME_NAME = isWin ? 'USERPROFILE' : 'HOME';
const HOME = process.env[HOME_NAME];

function getDefaultXFindConfigDir() {
  const defaultConfigDir = process.env.XDG_CONFIG_HOME
    ? process.env.XDG_CONFIG_HOME
    : path.join(HOME, '.config');
  return path.join(defaultConfigDir, 'xfind');
}

function getXFindPath() {
  return process.env.XFIND_PATH ? process.env.XFIND_PATH : path.join(HOME, 'src', 'xfind');
}

class FindConfig {
  constructor() {
    const xfindConfigDir = process.env.XFIND_CONFIG_DIR
      ? process.env.XFIND_CONFIG_DIR
      : getDefaultXFindConfigDir();
    const xfindPath = getXFindPath();
    const jsfindPath = path.join(xfindPath, 'javascript', 'jsfind');
    const dataPath = path.join(jsfindPath, 'data');
    const fileTypesPath = path.join(dataPath, 'filetypes.json');
    const findOptionsPath = path.join(dataPath, 'findoptions.json');
    const defaultFindSettingsPath = path.join(xfindConfigDir, 'settings.json');

    this.xfindPath = xfindPath;
    this.fileTypesPath = fileTypesPath;
    this.findOptionsPath = findOptionsPath;
    this.defaultFindSettingsPath = defaultFindSettingsPath;
  }
}

exports.FindConfig = FindConfig;
