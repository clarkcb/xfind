/*
 * argtokenizer.js
 *
 * tokenizes command line arguments
 */

const { ArgToken } = require('./argtoken');
const { ArgTokenType } = require('./argtokentype');
const { FindError } = require('./finderror');
const { FileUtil } = require('./fileutil');
const { stringToInt } = require('./stringutil');
const fs = require('fs');

const numModPattern = new RegExp('^\\d+[ckmgtp]$', 'i');

class ArgTokenizer {
  boolMap;
  strMap;
  intMap;

  constructor(options) {
    this.boolMap = {};
    this.strMap = {};
    this.intMap = {};
    for (const option of options) {
      if (option.argType === ArgTokenType.Bool) {
        this.boolMap[option.longArg] = option.longArg;
        if (option.shortArg) {
          this.boolMap[option.shortArg] = option.longArg;
        }
      } else if (option.argType === ArgTokenType.Str) {
        this.strMap[option.longArg] = option.longArg;
        if (option.shortArg) {
          this.strMap[option.shortArg] = option.longArg;
        }
      } else if (option.argType === ArgTokenType.Int) {
        this.intMap[option.longArg] = option.longArg;
        if (option.shortArg) {
          this.intMap[option.shortArg] = option.longArg;
        }
      }
    }
  }

  tokenizeSizeArg(argName, argValue) {
    let i = 0;
    let err = null;
    let argToken = null;
    if (argValue.search(numModPattern) > -1) {
      let num = parseInt(argValue.substring(0, argValue.length - 1), 10);
      let modifier = argValue.substring(argValue.length - 1).toLowerCase();
      if (modifier === 'k') {
        i = num * 1024;
      } else if (modifier === 'm') {
        i = num * 1024 * 1024;
      } else if (modifier === 'g') {
        i = num * 1024 * 1024 * 1024;
      } else if (modifier === 't') {
        i = num * 1024 * 1024 * 1024 * 1024;
      } else if (modifier === 'p') {
        i = num * 1024 * 1024 * 1024 * 1024 * 1024;
      }
      argToken = new ArgToken(this.intMap[argName], ArgTokenType.Int, i);
    } else {
      let i = stringToInt(argValue);
      if (isNaN(i)) {
        err = new Error(`Invalid value for option ${argName}: ${argValue}`);
      } else {
        argToken = new ArgToken(this.intMap[argName], ArgTokenType.Int, i);
      }
    }
    return { err, argToken };
  }

  tokenizeIntArg(argName, argValue) {
    if (['maxsize', 'minsize'].includes(argName)) {
      return this.tokenizeSizeArg(argName, argValue);
    }
    let i = stringToInt(argValue);
    let err = null;
    let argToken = null;
    if (isNaN(i)) {
      err = new Error(`Invalid value for option ${argName}: ${argValue}`);
    } else {
      argToken = new ArgToken(this.intMap[argName], ArgTokenType.Int, i);
    }
    return { err, argToken };
  }

  isValidArgName(argName) {
    return this.boolMap[argName] || this.strMap[argName] || this.intMap[argName];
  }

  tokenizeArgs(args) {
    let err = null;
    let argTokens = [];

    while (args && !err) {
      let arg = args.shift();
      if (!arg) {
        break;
      }
      if (arg.charAt(0) === '-') {
        let argNames = [];
        if (arg.length > 1) {
          if (arg.charAt(1) === '-') {
            if (arg.length > 2) {
              let longArg = arg.substring(2);
              if (longArg.indexOf('=') > -1) {
                let parts = longArg.split('=');
                if (parts.length > 0) {
                  longArg = parts[0];
                }
                if (parts.length > 1) {
                  args.unshift(parts[1]);
                }
              }
              if (this.isValidArgName(longArg)) {
                argNames.push(longArg);
              } else {
                err = new Error(`Invalid option: ${longArg}`);
                break;
              }
            } else {
              err = new Error(`Invalid option: ${arg}`);
              break;
            }
          } else {
            arg = arg.substring(1);
            for (const c of arg) {
              if (this.boolMap[c]) {
                argNames.push(this.boolMap[c]);
              } else if (this.strMap[c]) {
                argNames.push(this.strMap[c]);
              } else if (this.intMap[c]) {
                argNames.push(this.intMap[c]);
              } else {
                err = new Error(`Invalid option: ${c}`);
                break;
              }
            }
          }
        } else {
          err = new Error(`Invalid option: ${arg}`);
        }
        for (const argName of argNames) {
          if (this.boolMap[argName]) {
            argTokens.push(new ArgToken(this.boolMap[argName], ArgTokenType.Bool, true));
          } else if (this.strMap[argName] || this.intMap[argName] || argName === 'settings-file') {
            if (args.length > 0) {
              const argValue = args.shift();
              if (this.strMap[argName]) {
                argTokens.push(new ArgToken(this.strMap[argName], ArgTokenType.Str, argValue));
              } else if (this.intMap[argName]) {
                let argToken = null;
                ({ err, argToken } = this.tokenizeIntArg(argName, argValue));
                if (err) {
                  break;
                }
                argTokens.push(argToken);
              } else {
                argTokens.push(new ArgToken('settings-file', ArgTokenType.Str, argValue));
              }
            } else {
              err = new Error(`Missing value for option ${arg}`);
              break;
            }
          } else {
            err = new Error(`Invalid option: ${arg}`);
            break;
          }
        }
      } else {
        argTokens.push(new ArgToken('path', ArgTokenType.Str, arg));
      }
    }
    return { err, argTokens };
  }

  tokenizeArgsObj(argsObj) {
    let err = null;
    let argTokens = [];
    // keys are sorted so that output is consistent across all versions
    const argNames = Object.keys(argsObj).sort();
    for (const argName of argNames) {
      if (err) break;
      if (Object.prototype.hasOwnProperty.call(argsObj, argName)) {
        if (argsObj[argName] !== undefined && argsObj[argName] !== null) {
          // let longArg = this.argNameMap[argName];
          if (this.boolMap[argName]) {
            if (typeof argsObj[argName] === 'boolean') {
              argTokens.push(
                new ArgToken(this.boolMap[argName], ArgTokenType.Bool, argsObj[argName])
              );
            } else {
              err = new FindError(`Invalid value for option: ${argName}`);
            }
          } else if (this.strMap[argName]) {
            if (typeof argsObj[argName] === 'string') {
              argTokens.push(
                new ArgToken(this.strMap[argName], ArgTokenType.Str, argsObj[argName])
              );
            } else if (typeof argsObj[argName] === 'object' && Array.isArray(argsObj[argName])) {
              argsObj[argName].forEach((s) => {
                if (typeof s === 'string') {
                  argTokens.push(new ArgToken(this.strMap[argName], ArgTokenType.Str, s));
                } else {
                  err = new FindError(`Invalid value for option: ${argName}`);
                }
              });
            } else {
              err = new FindError(`Invalid value for option: ${argName}`);
            }
          } else if (this.intMap[argName]) {
            if (typeof argsObj[argName] === 'number') {
              argTokens.push(
                new ArgToken(this.intMap[argName], ArgTokenType.Int, argsObj[argName])
              );
            } else {
              let { err, argToken } = this.tokenizeIntArg(argName, argsObj[argName]);
              if (err) break;
              argTokens.push(argToken);
            }
          } else if (argName === 'settings-file') {
            argTokens.push(new ArgToken('settings-file', ArgTokenType.Str, argsObj[argName]));
          } else {
            err = new FindError(`Invalid option: ${argName}`);
          }
        } else {
          err = new FindError(`Missing value for option ${argName}`);
        }
      }
    }
    return { err, argTokens };
  }

  tokenizeJson(json) {
    let err;
    let argTokens = [];
    try {
      const obj = JSON.parse(json);
      return this.tokenizeArgsObj(obj);
    } catch (e) {
      if (e instanceof SyntaxError) {
        err = new FindError(`Invalid JSON in settings: ${e.message}`);
      } else {
        err = new FindError(`Error parsing settings JSON: ${e.message}`);
      }
      return { err, argTokens };
    }
  }

  tokenizeFile(filePath) {
    let err;
    let argTokens = [];
    const expandedPath = FileUtil.expandPath(filePath);
    if (fs.existsSync(expandedPath)) {
      if (expandedPath.endsWith('.json')) {
        let json = FileUtil.getFileContentsSync(expandedPath, 'utf-8');
        return this.tokenizeJson(json);
      }
      err = new FindError(`Invalid settings file (must be JSON): ${filePath}`);
      return { err, argTokens };
    } else {
      err = new FindError(`Settings file not found: ${filePath}`);
      return { err, argTokens };
    }
  }
}

exports.ArgTokenizer = ArgTokenizer;
