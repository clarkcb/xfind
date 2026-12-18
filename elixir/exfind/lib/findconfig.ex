defmodule ExFind.FindConfig do
  @moduledoc """
  Documentation for `ExFind.FindConfig`.
  """

  @default_xfind_path Path.join([System.user_home(), "src", "xfind"])
  @shared_name "shared"
  @file_types_name "filetypes.json"
  @find_options_name "findoptions.json"
  @version "0.1.0"

  def get_xfind_config_dir() do
    case System.get_env("XFIND_CONFIG_DIR") do
      xfind_config_dir when is_binary(xfind_config_dir) and byte_size(xfind_config_dir) > 0 ->
        xfind_config_dir
      _ ->
        case System.get_env("XDG_CONFIG_HOME") do
          default_config_dir when is_binary(default_config_dir) and byte_size(default_config_dir) > 0 ->
            Path.join([default_config_dir, "xfind"])
          _ -> Path.join([System.user_home(), ".config", "xfind"])
        end
    end
  end

  def get_default_find_settings_path() do
    xfind_config_dir = get_xfind_config_dir()
    Path.join([xfind_config_dir, "settings.json"])
  end

  def get_xfind_path() do
    System.get_env("XFIND_PATH") || @default_xfind_path
  end

  def get_file_types_path() do
    xfind_path = get_xfind_path()
    shared_path = Path.join([xfind_path, @shared_name])
    Path.join([shared_path, @file_types_name])
  end

  def get_find_options_path() do
    xfind_path = get_xfind_path()
    shared_path = Path.join([xfind_path, @shared_name])
    Path.join([shared_path, @find_options_name])
  end

  defstruct [:xfind_path, :file_types_path, :find_options_path, :default_find_settings_path, :version]

  def new() do
    __struct__([
      xfind_path: get_xfind_path(),
      file_types_path: get_file_types_path(),
      find_options_path: get_find_options_path(),
      default_find_settings_path: get_default_find_settings_path(),
      version: @version
    ])
  end
end
