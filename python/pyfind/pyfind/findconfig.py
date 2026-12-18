# -*- coding: utf-8 -*-
"""
###############################################################################
#
# findconfig.py
#
# Configuration values
#
###############################################################################
"""
import importlib.resources
import os


def get_xfind_config_dir() -> str:
    _home = os.getenv('HOME', '')
    _default_config_dir: str = os.getenv('XDG_CONFIG_HOME') or os.path.join(_home, '.config')
    _default_xfind_config_dir = os.path.join(_default_config_dir, 'xfind')
    _xfind_config_dir = os.getenv('XFIND_CONFIG_DIR') or _default_xfind_config_dir
    return _xfind_config_dir


class FindConfig:
    """FindConfig holds basic configuration."""

    __slots__ = ['file_types_path', 'find_options_path', 'default_find_settings_path']

    def __init__(self):
        """Create a new FindConfig instance."""

        # pyfind data package resources
        _data = importlib.resources.files('pyfind').joinpath('data')
        _file_types_path = _data.joinpath('filetypes.json')
        _find_options_path = _data.joinpath('findoptions.json')

        _xfind_config_dir = get_xfind_config_dir()
        _default_settings_path = os.path.join(_xfind_config_dir, 'settings.json')

        self.file_types_path = _file_types_path
        self.find_options_path = _find_options_path
        self.default_find_settings_path = _default_settings_path
