<?php

declare(strict_types=1);

namespace phpfind;

class ArgTokenizer {
    /**
     * @var array<string, string> $bool_map
     */
    private array $bool_map;
    /**
     * @var array<string, string> $str_map
     */
    private array $str_map;
    /**
     * @var array<string, string> $int_map
     */
    private array $int_map;

    /**
     * @param FindOption[] $options
     * @return void
     */
    public function __construct(array $options)
    {
        $this->bool_map = [];
        $this->str_map = [];
        $this->int_map = [];
        foreach ($options as $opt) {
            if ($opt->arg_type == ArgTokenType::Bool) {
                $this->bool_map[$opt->long_arg] = $opt->long_arg;
                if ($opt->short_arg != '') {
                    $this->bool_map[$opt->short_arg] = $opt->long_arg;
                }
            } elseif ($opt->arg_type == ArgTokenType::Str) {
                $this->str_map[$opt->long_arg] = $opt->long_arg;
                if ($opt->short_arg != '') {
                    $this->str_map[$opt->short_arg] = $opt->long_arg;
                }
            } elseif ($opt->arg_type == ArgTokenType::Int) {
                $this->int_map[$opt->long_arg] = $opt->long_arg;
                if ($opt->short_arg != '') {
                    $this->int_map[$opt->short_arg] = $opt->long_arg;
                }
            }
        }
    }

    /**
     * @param string $arg_name
     * @param string $arg_value
     * @return ArgToken
     * @throws FindException
     */
    public function tokenize_size_arg(string $arg_name, string $arg_value): ArgToken {
        $i = 0;
        if (is_numeric($arg_value)) {
            $i = intval($arg_value);
        } elseif (preg_match('/^\d+[ckmgtp]$/i', $arg_value)) {
            $i = intval(substr($arg_value, 0, strlen($arg_value) - 1));
            $modifier = strtolower($arg_value[strlen($arg_value) - 1]);
            if ($modifier == 'k') {
                $i = $i * 1024;
            } elseif ($modifier == 'm') {
                $i = $i * 1024 * 1024;
            } elseif ($modifier == 'g') {
                $i = $i * 1024 * 1024 * 1024;
            } elseif ($modifier == 't') {
                $i = $i * 1024 * 1024 * 1024 * 1024;
            } elseif ($modifier == 'p') {
                $i = $i * 1024 * 1024 * 1024 * 1024 * 1024;
            }
        } else {
            throw new FindException("Invalid value for option $arg_name: $arg_value");
        }
        return new ArgToken($arg_name, ArgTokenType::Int, $i);
    }

    /**
     * @param string $arg_name
     * @param string $arg_value
     * @return ArgToken
     * @throws FindException
     */
    public function tokenize_int_arg(string $arg_name, string $arg_value): ArgToken {
        if (in_array($arg_name, array("maxsize", "minsize"))) {
            return $this->tokenize_size_arg($arg_name, $arg_value);
        }
        $i = 0;
        if (is_numeric($arg_value)) {
            $i = intval($arg_value);
        } else {
            throw new FindException("Invalid value for option $arg_name: $arg_value");
        }
        return new ArgToken($arg_name, ArgTokenType::Int, $i);
    }

    private function is_valid_arg_name(string $arg_name): bool {
        return array_key_exists($arg_name, $this->bool_map)
            || array_key_exists($arg_name, $this->str_map)
            || array_key_exists($arg_name, $this->int_map);
    }

    /**
     * @param string[] $args
     * @return ArgToken[]
     * @throws FindException
     */
    public function tokenize_args(array $args): array
    {
        $arg_tokens = [];
        while (count($args) > 0) {
            $arg = array_shift($args);
            if ($arg[0] == '-') {
                $arg_names = array();
                if (strlen($arg) > 1) {
                    if ($arg[1] == '-') {
                        # it's a long arg
                        if (strlen($arg) > 2) {
                            $long_arg = substr($arg, 2);
                            if (str_contains($long_arg, '=')) {
                                $elems = explode('=', $long_arg);
                                $long_arg = $elems[0];
                                $arg_value = $elems[1];
                                array_unshift($args, $arg_value);
                            }
                            if ($this->is_valid_arg_name($long_arg)) {
                                $arg_names[] = $long_arg;
                            } else {
                                throw new FindException("Invalid option: $long_arg");
                            }
                        } else {
                            throw new FindException("Invalid option: $arg");
                        }
                    } else {
                        # it's a short arg, with possibly multiple args
                        $arg = substr($arg, 1);
                        foreach (str_split($arg) as $c) {
                            if (array_key_exists($c, $this->bool_map)) {
                                $arg_names[] = $this->bool_map[$c];
                            } elseif (array_key_exists($c, $this->str_map)) {
                                $arg_names[] = $this->str_map[$c];
                            } elseif (array_key_exists($c, $this->int_map)) {
                                $arg_names[] = $this->int_map[$c];
                            } else {
                                throw new FindException("Invalid option: $c");
                            }
                        }
                    }
                } else {
                    throw new FindException("Invalid option: $arg");
                }

                foreach ($arg_names as $arg_name) {
                    if (array_key_exists($arg_name, $this->bool_map)) {
                        $arg_tokens[] = new ArgToken($arg_name, ArgTokenType::Bool, true);
                        if (in_array($arg_name, array("help", "version"))) {
                            return $arg_tokens;
                        }
                    } elseif (array_key_exists($arg_name, $this->str_map)
                        || array_key_exists($arg_name, $this->int_map)) {
                        if (count($args) > 0) {
                            $val = array_shift($args);
                            if (array_key_exists($arg_name, $this->str_map)) {
                                $arg_tokens[] = new ArgToken($arg_name, ArgTokenType::Str, $val);
                            } elseif (array_key_exists($arg_name, $this->int_map)) {
                                $arg_tokens[] = $this->tokenize_int_arg($arg_name, $val);
                            }
                        } else {
                            throw new FindException("Missing value for $arg");
                        }
                    } else {
                        throw new FindException("Invalid option: $arg");
                    }
                }
            } else {
                $arg_tokens[] = new ArgToken('path', ArgTokenType::Str, $arg);
            }
        }
        return $arg_tokens;
    }

    /**
     * @param array $arg_map
     * @return ArgToken[]
     * @throws FindException
     */
    public function tokenize_arg_map(array $arg_map): array
    {
        $arg_names = array_keys($arg_map);
        # keys are sorted so that output is consistent across all versions
        sort($arg_names);
        $arg_tokens = [];
        foreach ($arg_names as $arg_name) {
            $arg_value = $arg_map[$arg_name];
            if (array_key_exists($arg_name, $this->bool_map)) {
                $long_arg = $this->bool_map[$arg_name];
                if (is_bool($arg_value)) {
                    $arg_tokens[] = new ArgToken($long_arg, ArgTokenType::Bool, $arg_value);
                    if (in_array($long_arg, array("help", "version"))) {
                        return $arg_tokens;
                    }
                } else {
                    throw new FindException("Invalid value for option $arg_name: $arg_value");
                }
            } elseif (array_key_exists($arg_name, $this->str_map)) {
                $long_arg = $this->str_map[$arg_name];
                if (is_array($arg_value)) {
                    foreach ($arg_value as $val) {
                        if (is_string($val)) {
                            $arg_tokens[] = new ArgToken($long_arg, ArgTokenType::Str, $val);
                        } else {
                            throw new FindException("Invalid value for option $arg_name: $val");
                        }
                    }
                } elseif (is_string($arg_value)) {
                    $arg_tokens[] = new ArgToken($long_arg, ArgTokenType::Str, $arg_value);
                } else {
                    throw new FindException("Invalid value for option $arg_name: $arg_value");
                }
            } elseif (array_key_exists($arg_name, $this->int_map)) {
                $long_arg = $this->int_map[$arg_name];
                if (is_int($arg_value)) {
                    $arg_tokens[] = new ArgToken($long_arg, ArgTokenType::Int, $arg_value);
                } elseif (is_string($arg_value)) {
                    $arg_tokens[] = $this->tokenize_int_arg($arg_name, $arg_value);
                } else {
                    throw new FindException("Invalid value for option $arg_name: $arg_value");
                }
            } else {
                throw new FindException("Invalid option: $arg_name");
            }
        }
        return $arg_tokens;
    }

    /**
     * @param string $json
     * @return ArgToken[]
     * @throws FindException
     */
    public function tokenize_json(string $json): array
    {
        if (trim($json) === '') {
            return [];
        }
        try {
            $json_obj = (array)json_decode(trim($json), true, 512, JSON_THROW_ON_ERROR);
            return $this->tokenize_arg_map($json_obj);
        } catch (\JsonException $e) {
            throw new FindException($e->getMessage());
        }
    }

    /**
     * @param string $file_path
     * @return ArgToken[]
     * @throws FindException
     */
    public function tokenize_file(string $file_path): array
    {
        $expanded_path = FileUtil::expand_path($file_path);
        if (!file_exists($expanded_path)) {
            throw new FindException('Settings file not found: ' . $file_path);
        }
        if (!str_ends_with($expanded_path, '.json')) {
            throw new FindException('Invalid settings file (must be JSON): ' . $file_path);
        }
        $json = file_get_contents($expanded_path);
        return $this->tokenize_json($json);
    }
}
