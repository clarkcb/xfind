/*
 * findconfig.ts
 *
 * Configuration values
 */

'use strict';

import * as path from 'path';

const isWin: boolean = /^win/.test(process.platform);

const HOME_NAME: string = isWin ? 'USERPROFILE' : 'HOME';
export const HOME: string = process.env[HOME_NAME] || '';

function getDefaultXFindConfigDir() {
  const defaultConfigDir = process.env.XDG_CONFIG_HOME
    ? process.env.XDG_CONFIG_HOME
    : path.join(HOME, '.config');
  return path.join(defaultConfigDir, 'xfind');
}

function getXFindPath() {
  return process.env.XFIND_PATH ? process.env.XFIND_PATH : path.join(HOME, 'src', 'xfind');
}

export class FindConfig {
  xfindPath: string;
  fileTypesPath: string;
  findOptionsPath: string;
  defaultFindSettingsPath: string;

  constructor() {
    const xfindConfigDir = process.env.XFIND_CONFIG_DIR
      ? process.env.XFIND_CONFIG_DIR
      : getDefaultXFindConfigDir();
    const xfindPath = getXFindPath();
    const tsfindPath = path.join(xfindPath, 'typescript', 'tsfind');
    const dataPath = path.join(tsfindPath, 'data');
    const fileTypesPath = path.join(dataPath, 'filetypes.json');
    const findOptionsPath = path.join(dataPath, 'findoptions.json');
    const defaultFindSettingsPath = path.join(xfindConfigDir, 'settings.json');

    this.xfindPath = xfindPath;
    this.fileTypesPath = fileTypesPath;
    this.findOptionsPath = findOptionsPath;
    this.defaultFindSettingsPath = defaultFindSettingsPath;
  }
}
