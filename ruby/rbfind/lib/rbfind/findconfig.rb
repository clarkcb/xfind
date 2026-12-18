# frozen_string_literal: true

module RbFind

  # FindConfig - basic config info
  class FindConfig
    attr_reader :file_types_path
    attr_reader :find_options_path
    attr_reader :default_find_settings_path

    def initialize
      @file_types_path = File.realpath(File.join(File.dirname(__FILE__), "../../data/filetypes.json"))
      @find_options_path = File.realpath(File.join(File.dirname(__FILE__), "../../data/findoptions.json"))
      default_config_dir = ENV['XDG_CONFIG_HOME']
      default_config_dir = File.join(ENV['HOME'], '.config') if default_config_dir.nil? || default_config_dir.empty?
      default_xfind_config_dir = File.join(default_config_dir, 'xfind')
      xfind_config_dir = ENV['XFIND_CONFIG_DIR']
      xfind_config_dir = default_xfind_config_dir if xfind_config_dir.nil? || xfind_config_dir.empty?
      @default_find_settings_path = File.join(xfind_config_dir, 'settings.json')
    end
  end
end
