// BTT-Plugin-Name: Dotfiles Directory Search
// BTT-Plugin-Identifier: com.mnewt.btt.directory-search
// BTT-Plugin-Type: Launcher
// BTT-Plugin-Icon: folder
// Searches local Spotlight metadata; never enumerates file contents or uses the clipboard.

import AppKit

// The generator fills this with the launcher.directories settings from config.mjs.
private let configurationBase64 = "__DOTFILES_DIRECTORY_SEARCH_CONFIG__"

private struct DirectorySettings: Decodable {
    let launcherID: String
    let searchFolders: [String]
    let excludedFolders: [String]
    let maxResults: Int
}

final class DotfilesDirectorySearch: NSObject, BTTLauncherPluginInterface {
    weak var delegate: (any BTTLauncherPluginDelegate)?

    private let settings: DirectorySettings? = {
        guard let data = Data(base64Encoded: configurationBase64),
              let settings = try? JSONDecoder().decode(DirectorySettings.self, from: data),
              !settings.launcherID.isEmpty,
              (1...100).contains(settings.maxResults),
              !settings.searchFolders.isEmpty,
              (settings.searchFolders + settings.excludedFolders).allSatisfy({ $0.hasPrefix("/") })
        else {
            NSLog("Dotfiles Directory Search: invalid or ungenerated configuration; plugin disabled. Run bin/update-bettertouchtool to install the configured source.")
            return nil
        }
        return settings
    }()
    private var query: NSMetadataQuery?
    private var observer: NSObjectProtocol?
    private var timeout: DispatchWorkItem?
    private var pending: (([BTTLauncherPluginResult]?) -> Void)?

    static func launcherPluginName() -> String { "Dotfiles Directory Search" }
    static func launcherPluginDescription() -> String {
        "Type a directory name; Return opens its contents in Finder. Space searches all files instead."
    }
    static func launcherPluginIcon() -> String { "folder" }

    func loadLauncherResults(
        for context: BTTLauncherPluginContext,
        completion: @escaping ([BTTLauncherPluginResult]?) -> Void
    ) {
        finish(with: [])
        guard let settings else {
            completion([])
            return
        }
        let raw = context.query ?? ""
        let term = raw.trimmingCharacters(in: .whitespacesAndNewlines)
        // Check the raw prompt first: a leading space belongs to BTT's built-in search.
        guard context.launcherID == settings.launcherID,
              !raw.hasPrefix(" "), !term.isEmpty else {
            completion([])
            return
        }

        let search = NSMetadataQuery()
        search.searchScopes = settings.searchFolders
        search.predicate = NSPredicate(
            format: "kMDItemContentType == %@ AND kMDItemFSName CONTAINS[cd] %@",
            "public.folder", term
        )
        query = search
        pending = completion
        observer = NotificationCenter.default.addObserver(
            forName: .NSMetadataQueryDidFinishGathering, object: search, queue: .main
        ) { [weak self] _ in
            guard let self, self.query === search else { return }
            search.disableUpdates()
            let paths = (search.results as? [NSMetadataItem] ?? []).compactMap {
                $0.value(forAttribute: NSMetadataItemPathKey) as? String
            }
            self.finish(with: self.results(paths: paths, term: term))
        }
        let deadline = DispatchWorkItem { [weak self] in
            guard let self, self.query === search else { return }
            self.finish(with: [])
        }
        timeout = deadline
        DispatchQueue.main.asyncAfter(deadline: .now() + 5, execute: deadline)
        if !search.start() { finish(with: []) }
    }

    private func finish(with results: [BTTLauncherPluginResult]) {
        timeout?.cancel()
        timeout = nil
        if let observer { NotificationCenter.default.removeObserver(observer) }
        observer = nil
        query?.stop()
        query = nil
        let completion = pending
        pending = nil
        completion?(results)
    }

    private func results(paths: [String], term: String) -> [BTTLauncherPluginResult] {
        guard let settings else { return [] }
        let folders = Set(paths).map { URL(fileURLWithPath: $0, isDirectory: true) }
            .filter { url in
                guard !settings.excludedFolders.contains(where: { url.path == $0 || url.path.hasPrefix($0 + "/") })
                else { return false }
                guard !url.pathComponents.contains(where: { $0.hasPrefix(".") }),
                      let info = try? url.resourceValues(forKeys: [.isDirectoryKey, .isPackageKey])
                else { return false }
                return info.isDirectory == true && info.isPackage != true
            }
        func score(_ url: URL) -> Int {
            let name = url.lastPathComponent.folding(options: [.caseInsensitive, .diacriticInsensitive], locale: nil)
            let input = term.folding(options: [.caseInsensitive, .diacriticInsensitive], locale: nil)
            return name == input ? 100 : name.hasPrefix(input) ? 80 : 50
        }
        return folders.sorted {
            if score($0) != score($1) { return score($0) > score($1) }
            return $0.path.localizedStandardCompare($1.path) == .orderedAscending
        }.prefix(settings.maxResults).map { url in
            let row = BTTLauncherPluginResult()
            row.itemIdentifier = url.path
            row.title = url.lastPathComponent
            row.subtitle = url.path
            row.systemImageName = "folder"
            row.trailingHint = "Open in Finder ↩"
            row.primaryActionIdentifier = "open-directory"
            row.searchMatchPriority = NSNumber(value: score(url))
            row.sortOrder = -100
            // No child route: Return executes the action rather than browsing within BTT.
            row.opensChildrenByDefault = false
            return row
        }
    }

    func performAction(
        forItemIdentifier itemIdentifier: String,
        actionIdentifier: String?,
        context: BTTLauncherPluginContext
    ) -> BTTLauncherPluginActionResult? {
        let result = BTTLauncherPluginActionResult()
        guard let settings else {
            result.success = false
            result.message = "Directory Search is not configured. Run bin/update-bettertouchtool."
            return result
        }
        let url = URL(fileURLWithPath: itemIdentifier, isDirectory: true)
        guard context.launcherID == settings.launcherID,
              actionIdentifier == "open-directory",
              (try? url.resourceValues(forKeys: [.isDirectoryKey]).isDirectory) == true,
              let finder = NSWorkspace.shared.urlForApplication(withBundleIdentifier: "com.apple.finder")
        else {
            result.success = false
            result.message = "The directory no longer exists or Finder is unavailable."
            return result
        }

        // Close the Launcher before asking Finder to activate. Open the URL itself,
        // never selectFile/reveal, which would open the containing directory instead.
        result.success = true
        result.closeLauncher = true
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.15) {
            let configuration = NSWorkspace.OpenConfiguration()
            configuration.activates = true
            NSWorkspace.shared.open([url], withApplicationAt: finder, configuration: configuration) { app, error in
                DispatchQueue.main.async {
                    if let app, error == nil {
                        app.activate(options: [.activateAllWindows])
                    } else {
                        let alert = NSAlert()
                        alert.messageText = "Could not open directory in Finder"
                        alert.informativeText = error?.localizedDescription ?? url.path
                        alert.runModal()
                    }
                }
            }
        }
        return result
    }

    deinit {
        timeout?.cancel()
        query?.stop()
        if let observer { NotificationCenter.default.removeObserver(observer) }
    }
}
