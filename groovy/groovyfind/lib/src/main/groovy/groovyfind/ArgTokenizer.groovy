package groovyfind

import groovy.transform.CompileStatic

import java.nio.file.Files
import java.nio.file.Paths

import groovy.json.JsonSlurper

import java.util.regex.Pattern
import java.util.stream.Collectors

@CompileStatic
class ArgTokenizer {
    private Map<String, String> boolMap = new HashMap<>()
    private Map<String, String> strMap = new HashMap<>()
    private Map<String, String> intMap = new HashMap<>()
    private Map<String, String> longMap = new HashMap<>()

    private static final Pattern NUM_MOD_PATTERN = Pattern.compile('^\\d+[ckmgtp]$', Pattern.CASE_INSENSITIVE)

    ArgTokenizer(final List<Option> options) {
        options.each { opt ->
            if (opt.argType() == ArgTokenType.BOOL) {
                this.boolMap.put(opt.longArg(), opt.longArg())
                if (opt.shortArg() != null) {
                    this.boolMap.put(opt.shortArg(), opt.longArg())
                }
            } else if (opt.argType() == ArgTokenType.STR) {
                this.strMap.put(opt.longArg(), opt.longArg())
                if (opt.shortArg() != null) {
                    this.strMap.put(opt.shortArg(), opt.longArg())
                }
            } else if (opt.argType() == ArgTokenType.INT) {
                this.intMap.put(opt.longArg(), opt.longArg())
                if (opt.shortArg() != null) {
                    this.intMap.put(opt.shortArg(), opt.longArg())
                }
            } else if (opt.argType() == ArgTokenType.LONG) {
                this.longMap.put(opt.longArg(), opt.longArg())
                if (opt.shortArg() != null) {
                    this.longMap.put(opt.shortArg(), opt.longArg())
                }
            }
        }
    }

    ArgToken tokenizeSizeArg(final String argName, final String argVal) throws FindException {
        long lng
        try {
            lng = Long.parseLong(argVal)
        } catch (NumberFormatException ignored) {
            if (NUM_MOD_PATTERN.matcher(argVal).matches()) {
                var numberPart = argVal.substring(0, argVal.length() - 1)
                var modifier = argVal.substring(argVal.length() - 1).toLowerCase()
                try {
                    lng = Long.parseLong(numberPart)
                    switch (modifier) {
                        case "k" -> lng = lng * 1024 // kilobytes
                        case "m" -> lng = lng * 1024 * 1024 // megabytes
                        case "g" -> lng = lng * 1024 * 1024 * 1024 // gigabytes
                        case "t" -> lng = lng * 1024 * 1024 * 1024 * 1024 // terabytes
                        case "p" -> lng = lng * 1024 * 1024 * 1024 * 1024 * 1024 // petabytes
                    }
                } catch (NumberFormatException e) {
                    throw new FindException("Invalid value for option " + argName + ": " + argVal)
                }
            } else {
                throw new FindException("Invalid value for option " + argName + ": " + argVal)
            }
        }
        return new ArgToken(argName, ArgTokenType.LONG, lng)
    }

    ArgToken tokenizeLongArg(final String argName, final String argVal) throws FindException {
        if (argName == "maxsize" || argName == "minsize") {
            return tokenizeSizeArg(argName, argVal)
        }
        long lng
        try {
            lng = Long.parseLong(argVal)
        } catch (NumberFormatException ignored) {
            throw new FindException("Invalid value for option " + argName + ": " + argVal)
        }
        return new ArgToken(argName, ArgTokenType.LONG, lng)
    }
    private boolean isValidArgName(final String argName) {
        return boolMap.containsKey(argName)
                || strMap.containsKey(argName)
                || intMap.containsKey(argName)
                || longMap.containsKey(argName);
    }


    List<ArgToken> tokenizeArgs(final String[] args) throws FindException {
        List<ArgToken> argTokens = new ArrayList<>()
        Deque<String> deque = new ArrayDeque<>(Arrays.asList(args))
        var stop = false
        while (!deque.isEmpty() && !stop) {
            var arg = deque.removeFirst()
            if (arg.startsWith("-")) {
                var argNames = new ArrayList<String>()
                if (arg.startsWith("--")) {
                    if (arg.length() < 3) {
                        throw new FindException("Invalid option: " + arg)
                    }
                    arg = arg.substring(2)
                    if (arg.contains("=")) {
                        var parts = arg.split("=", 2)
                        if (parts.length != 2) {
                            throw new FindException("Invalid option: " + arg)
                        }
                        arg = parts[0]
                        var value = parts[1]
                        deque.addFirst(value)
                    if (!isValidArgName(arg)) {
                        throw new FindException("Invalid option: " + arg)
                    }
                    }
                    argNames.add(arg)
                } else if (arg.length() > 1) {
                    arg = arg.substring(1)
                    for (char c : arg.toCharArray()) {
                        var cs = String.valueOf(c)
                        if (boolMap.containsKey(cs)) {
                            argNames.add(boolMap.get(cs))
                        } else if (strMap.containsKey(cs)) {
                            argNames.add(strMap.get(cs))
                        } else if (intMap.containsKey(cs)) {
                            argNames.add(intMap.get(cs))
                        } else if (longMap.containsKey(cs)) {
                            argNames.add(longMap.get(cs))
                        } else {
                            throw new FindException("Invalid option: -" + c)
                        }
                    }
                } else {
                    throw new FindException("Invalid option: " + arg)
                }

                for (String argName : argNames) {
                    if (this.boolMap.containsKey(argName)) {
                        String longName = this.boolMap.get(argName)
                        argTokens.add(new ArgToken(longName, ArgTokenType.BOOL, true))
                        if (longName == "help" || longName == "version") {
                            stop = true
                            break
                        }
                    } else if (this.strMap.containsKey(argName)
                            || this.intMap.containsKey(argName)
                            || this.longMap.containsKey(argName)
                            || argName == "settings-file") {
                        if (!deque.isEmpty()) {
                            String argVal = deque.remove()
                            if (this.strMap.containsKey(argName)) {
                                argTokens.add(new ArgToken(this.strMap.get(argName), ArgTokenType.STR, argVal))
                            } else if (this.intMap.containsKey(argName)) {
                                argTokens.add(new ArgToken(this.intMap.get(argName), ArgTokenType.INT, Integer.parseInt(argVal)))
                            } else if (this.longMap.containsKey(argName)) {
                                argTokens.add(tokenizeLongArg(argName, argVal))
                            } else if (argName == "settings-file") {
                                argTokens.add(new ArgToken(argName, ArgTokenType.STR, argVal))
                            } else {
                                throw new FindException("Invalid option: " + arg)
                            }
                        } else {
                            throw new FindException("Missing value for option " + arg)
                        }
                    } else {
                        throw new FindException("Invalid option: " + arg)
                    }
                }
            } else {
                // treat as a path
                var path = 'path'
                argTokens.add(new ArgToken(path, ArgTokenType.STR, arg))
            }
        }
        return argTokens
    }

    List<ArgToken> tokenizeArgMap(final Map<String, Object> argMap) throws FindException {
        List<ArgToken> argTokens = new ArrayList<>()
        var keys = argMap.keySet().stream().sorted().collect(Collectors.toList())
        for (var k : keys) {
            var v = argMap.get(k)
            if (this.boolMap.containsKey(k)) {
                if (v instanceof Boolean) {
                    argTokens.add(new ArgToken(this.boolMap.get(k), ArgTokenType.BOOL, v))
                } else {
                    throw new FindException("Invalid value for option " + k + ": " + v)
                }
            } else if (this.strMap.containsKey(k)) {
                if (v instanceof String) {
                    argTokens.add(new ArgToken(this.strMap.get(k), ArgTokenType.STR, v))
                } else if (v instanceof List) {
                    for (int i = 0; i < ((List) v).size(); i++) {
                        Object item = ((List) v)[i]
                        if (item instanceof String) {
                            argTokens.add(new ArgToken(this.strMap.get(k), ArgTokenType.STR, item))
                        } else {
                            throw new FindException("Invalid value for option " + k + ": " + item)
                        }
                    }
                } else {
                    throw new FindException("Invalid value for option " + k + ": " + v)
                }
            } else if (this.intMap.containsKey(k)) {
                if (v instanceof Integer) {
                    argTokens.add(new ArgToken(this.intMap.get(k), ArgTokenType.INT, v))
                } else if (v instanceof Long) {
                    argTokens.add(new ArgToken(this.intMap.get(k), ArgTokenType.INT, v.intValue()))
                } else {
                    throw new FindException("Invalid value for option " + k + ": " + v)
                }
            } else if (this.longMap.containsKey(k)) {
                if (v instanceof Long) {
                    argTokens.add(new ArgToken(this.longMap.get(k), ArgTokenType.LONG, v))
                } else if (v instanceof Integer) {
                    argTokens.add(new ArgToken(this.longMap.get(k), ArgTokenType.LONG, v.longValue()))
                } else if (v instanceof String s) {
                    argTokens.add(tokenizeLongArg(k, s))
                } else {
                    throw new FindException("Missing value for option " + k)
                }
            } else {
                throw new FindException("Invalid key in JSON: " + k)
            }
        }
        return argTokens
    }

    List<ArgToken> tokenizeJson(final String json) throws FindException {
        try {
            JsonSlurper jsonSlurper = new JsonSlurper()
            def jsonObj = jsonSlurper.parseText(json)
            assert jsonObj instanceof Map
            return tokenizeArgMap((Map<String, Object>) jsonObj)
        } catch (FindException e) {
            throw e
        } catch (Exception e) {
            throw new FindException("Error parsing JSON settings: ${e.message}")
        }
    }

    List<ArgToken> tokenizeFilePath(final String filePath) throws FindException {
        var path = FileUtil.expandPath(Paths.get(filePath))
        if (!Files.exists(path)) {
            throw new FindException("Settings file not found: " + filePath)
        }
        if (!filePath.endsWith(".json")) {
            throw new FindException("Invalid settings file (must be JSON): " + filePath)
        }
        try {
            return tokenizeJson(FileUtil.getFileContents(path))
        } catch (FileNotFoundException ignored) {
            throw new FindException("Settings file not found: " + filePath)
        } catch (IOException ignored) {
            throw new FindException("IOException reading settings file: " + filePath)
        } catch (Exception e) {
            if (e instanceof FindException) {
                throw e
            }
            throw new FindException("Exception: " + e.getMessage())
        }
    }
}
