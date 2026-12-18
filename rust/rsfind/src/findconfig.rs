use std::env;
use std::fs;

use serde::{Deserialize, Serialize};

#[derive(Clone, Debug)]
pub struct FindConfig {
    pub xfind_path: String,
    pub shared_path: String,
    pub file_types_path: String,
    pub find_options_path: String,
    pub default_find_settings_path: String,
    pub version: String,
}

#[derive(Serialize, Deserialize)]
pub struct JsonFindConfig {
    xfindconfigdir: String,
    xfindpath: String,
    version: String,
}

pub const VERSION: &str = "1.0.0";

fn get_xfind_config_dir() -> String {
    match env::var("XFIND_CONFIG_DIR") {
        Ok(_xfind_config_dir) if !_xfind_config_dir.is_empty() => {
            _xfind_config_dir
        }
        _ => {
            match env::var("XDG_CONFIG_HOME") {
                Ok(default_config_dir) if !default_config_dir.is_empty() => {
                    default_config_dir + "/xfind"
                }
                _ => {
                    env::var("HOME").unwrap() + "/.config/xfind"
                }
            }
        }
    }
}

fn get_xfind_path() -> String {
    match env::var("XFIND_PATH") {
        Ok(_xfind_path) => {
            _xfind_path
        }
        Err(_) => {
            env::var("HOME").unwrap() + "/src/xfind"
        }
    }
}

impl FindConfig {
    pub fn new() -> FindConfig {
        let xfind_config_dir: String = get_xfind_config_dir();
        let xfind_path: String = get_xfind_path();
        let version = String::from(VERSION);
        FindConfig::for_values(xfind_config_dir, xfind_path, version)
    }

    pub fn for_values(xfind_config_dir: String, xfind_path: String, version: String) -> FindConfig {
        let shared_path = xfind_path.clone() + "/shared";
        FindConfig {
            xfind_path: xfind_path.clone(),
            shared_path: shared_path.clone(),
            file_types_path: shared_path.clone() + "/filetypes.json",
            find_options_path: shared_path.clone() + "/findoptions.json",
            default_find_settings_path: xfind_config_dir.clone() + "/settings.json",
            version,
        }
    }

    pub fn from_json_file(json_file_path: String) -> FindConfig {
        let contents = fs::read_to_string(json_file_path)
            .expect("Something went wrong reading the config file");
        let json_config: JsonFindConfig = serde_json::from_str(&contents).unwrap();
        FindConfig::for_values(json_config.xfindconfigdir, json_config.xfindpath, json_config.version)
    }
}
