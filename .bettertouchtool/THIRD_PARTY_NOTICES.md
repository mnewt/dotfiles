# Third-party BetterTouchTool plugins

The files below were downloaded from the BetterTouchTool community plugin gallery.
They are third-party code; the directory-search plugin is local code.

| Local file | Author source | Gallery source | Local changes |
| --- | --- | --- | --- |
| `plugins/CopyPathAction.swift` | [Subhash Jha's CopyPathAction.swift](https://github.com/jhasubhash/btt-plugins/blob/main/CopyPathAction.swift) | [Copy Path / URL](https://github.com/folivoraAI/BetterTouchToolPlugins/tree/c8eb62566fe6c93fb1fdf10f000c63f9656e8ca0/plugins/community/action-copy-path-url) | Firefox URL extraction uses a bounded Accessibility traversal of the toolbar and page URL instead of the direct-text-field AppleScript lookup. Adds Firefox URL normalization, accessibility initialization, and failure diagnostics. Attribution comments added. |
| `plugins/VSCodeLauncher.swift` | [Subhash Jha's VSCodeLauncher.swift](https://github.com/jhasubhash/btt-plugins/blob/main/VSCodeLauncher.swift) | [Code Launcher](https://github.com/folivoraAI/BetterTouchToolPlugins/tree/c8eb62566fe6c93fb1fdf10f000c63f9656e8ca0/plugins/community/launcher-vscode) | Attribution comments only; plugin behavior unchanged. |

Copyright (c) Subhash Jha and contributors to jhasubhash/btt-plugins.

The author's repository currently publishes an MIT license, with copyright
Copyright (c) 2026 Subhash Jha. The verbatim notice is retained in
[licenses/jhasubhash-btt-plugins-LICENSE.txt](licenses/jhasubhash-btt-plugins-LICENSE.txt).
Upstream license: <https://github.com/jhasubhash/btt-plugins/blob/main/LICENSE>.

The gallery repository also publishes an MIT license, with copyright
Copyright (c) 2019 folivora.AI GmbH. Its verbatim notice is retained in
[licenses/folivora-BetterTouchToolPlugins-LICENSE.txt](licenses/folivora-BetterTouchToolPlugins-LICENSE.txt)
for gallery contributions.

Provenance checked on December 8, 2026 against gallery revision
`c8eb62566fe6c93fb1fdf10f000c63f9656e8ca0`. Both gallery manifests record an
original import from author revision `c8a095204b44e3fe8c5bb0e0455b24744453f916`
and state that no explicit author license existed at that earlier import time.
The current author license above was verified separately; that historical
gallery statement is not used to infer a license.

Preserve these notices and the Firefox patch when refreshing downloaded sources.
The updater installs only `.swift` plugin sources; these notices remain in the repository.
