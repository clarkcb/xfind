//
//  FindConfig.swift
//  swiftfind
//
//  Created by Cary Clark on 5/12/15.
//  Copyright (c) 2015 Cary Clark. All rights reserved.
//

import Foundation

public struct FindConfig {
    public let xfindPath: String
    public let sharedPath: String
    public let fileTypesPath: String
    public let findOptionsPath: String
    public let defaultFindSettingsPath: String

    static func getXFindConfigDir() -> String {
        var xFindConfigDir: String
        if let xFindEnvConfigDir = ProcessInfo.processInfo.environment["XFIND_CONFIG_DIR"],
           !xFindEnvConfigDir.isEmpty {
            xFindConfigDir = xFindEnvConfigDir
        } else {
            var defaultConfigDir: String
            if let defaultEnvConfigDir = ProcessInfo.processInfo.environment["XDG_CONFIG_HOME"],
               !defaultEnvConfigDir.isEmpty {
                defaultConfigDir = defaultEnvConfigDir
            } else {
                defaultConfigDir = "\(NSHomeDirectory())/.config"
            }
            xFindConfigDir = "\(defaultConfigDir)/xfind"
        }
        return xFindConfigDir
    }

    static func getXFindPath() -> String {
        var xFindPath: String
        if let xFindEnvPath = ProcessInfo.processInfo.environment["XFIND_PATH"] {
            xFindPath = xFindEnvPath
        } else {
            xFindPath = "\(NSHomeDirectory())/src/xfind"
        }
        return xFindPath
    }

    public init() {
        xfindPath = FindConfig.getXFindPath()
        sharedPath = "\(xfindPath)/shared"
        fileTypesPath = "\(sharedPath)/filetypes.json"
        findOptionsPath = "\(sharedPath)/findoptions.json"
        defaultFindSettingsPath = "\(FindConfig.getXFindConfigDir())/settings.json"
    }
}
