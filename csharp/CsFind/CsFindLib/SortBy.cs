using System;

namespace CsFindLib;

public enum SortBy
{
	FilePath,
	FileName,
	FileSize,
	FileType,
	LastMod
}

public static class SortByUtil
{
	public static SortBy GetSortByFromName(string sortByName)
	{
		if (Enum.TryParse<SortBy>(sortByName, out var sortBy))
		{
			return sortBy;
		}
		return sortByName.ToUpper() switch
		{
			"NAME" => SortBy.FileName,
			"SIZE" => SortBy.FileSize,
			"TYPE" => SortBy.FileType,
			"MTIME" => SortBy.LastMod,
			_ => SortBy.FilePath
		};
	}

	public static string GetNameFromSortBy(SortBy? sortBy)
	{
		return sortBy switch
		{
			SortBy.FileName => "filename",
			SortBy.FileSize => "filesize",
			SortBy.FileType => "filetype",
			SortBy.LastMod => "lastmod",
			_ => "filepath"
		};
	}
}
