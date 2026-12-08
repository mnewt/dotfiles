# Unified BetterTouchTool configuration

This preset replaces the automation currently supplied by Hammerspoon,
Karabiner-Elements, and Alfred in this repository. The generated preset is
`.bettertouchtool/dotfiles-unified.bttpreset`.

## Install

1. Install and launch BetterTouchTool, then grant Accessibility and Automation
   permissions.
2. In BetterTouchTool, enable **Settings → Scripting BTT → Command Line**, then
   restart BetterTouchTool once.
3. Run `bin/update-bettertouchtool`. It regenerates the preset and replaces the
   existing `dotfiles-unified` preset through BTT's supported CLI.
4. Make `dotfiles-unified` the master preset and disable the old Hammerspoon,
   Karabiner-Elements, and Alfred login items after confirming the shortcuts.
5. In System Settings, leave Caps Lock mapped to Caps Lock. BetterTouchTool needs
   to receive the original key to turn it into Hyper.
6. Keep BetterTouchTool's "Restore window size if dragged away" snapping option
   enabled so Hyper+Z can restore the previous frame.

After any source change, update the running configuration with one command:

```sh
bin/update-bettertouchtool
```

Use `bin/update-bettertouchtool --generate-only` for validation without changing
the running BetterTouchTool configuration.

## Editing the configuration

Edit `.bettertouchtool/config.mjs`, then run `bin/update-bettertouchtool`.
For example, `launcher.shortcut: "cmd+space"` sets the Launcher toggle,
`apps: { "hyper+f": "Firefox" }` binds an app, and
`bindings: { "hyper+left": "leftHalf" }` assigns a named action.
Keep these entries inside the corresponding existing objects.

Shortcut strings use `cmd`, `ctrl`, `option`, `shift`, `fn`, or `hyper`,
followed by a key, separated by `+`. Keys are case-sensitive: letters use
lowercase; named keys include `space`, `left`, `pageDown`, and `forwardDelete`.
Punctuation such as `,`, `.`, `=`, and `-` can be written directly.

The config also holds app path overrides, editing remaps and their exclusions,
and the Jump Desktop pass-through policy. Remap rows contain a description,
input shortcut, optional modifiers to carry through, and output shortcuts.
Global extra remaps may specify `"always"` as a fifth field to bypass editing
exclusions. Descriptions are also used to generate stable trigger UUIDs.

`generate-preset.mjs` translates these preferences into BTT fields and validates
keys, modifiers, action names, duplicate shortcuts, and UUIDs before writing the
preset. Its `actions` catalog contains the available named actions and their
BTT-specific implementations. Only edit it when adding a new kind of action.
Caps Lock's special encoding and Shift exclusion are kept in this adapter.

`toggle-caffeinate.sh` contains the sleep toggle logic. The generator embeds it
in the preset, passing the native indicator's absolute path as an argument.
The updater compiles `caffeinate-indicator.swift` when needed, imports the preset
in place, and synchronizes the icon with the current caffeinate state.
`--generate-only` validates and writes the preset without compiling or touching BTT.

Treat `dotfiles-unified.bttpreset` as generated output. GUI changes to this
preset are replaced by the next update; make persistent changes in the source.

### Opening folders from the Launcher

Press Command+Space and start typing a directory name. The Dotfiles Directory
Search plugin adds folder-only results alongside the normal app/command results.
Select a folder result marked **Open in Finder ↩** and press Return to open that
folder's contents in Finder. It does not enter BTT's browser or reveal the parent.
Finder is explicitly activated after the Launcher closes.

Start the query with a space to use BTT's normal search for **all files and folders**.
The plugin returns no results for these queries, so their built-in behavior is
unchanged. Keep File Search enabled in Launcher settings.

Configure `launcher.directories` in `config.mjs`: `searchFolders` defaults to
your home directory, `excludedFolders` omits `~/Library`, and `maxResults` is 20.
`~` and `~/` expand on the machine generating the config. Searches use Spotlight's
local folder-name index and respect its indexing/privacy limitations. Hidden
directories and application packages are omitted. Exact names rank before
prefixes and substrings. This does not scan file contents or touch the clipboard.

`bin/update-bettertouchtool` generates and checks the Swift plugins against the
installed BTT API, then installs them into BTT's Plugins folder only when changed.
On first installation or a source change, accept BTT's **Compile & Load** prompt
if shown. Ensure **Launcher Plugins** is enabled and its results can appear in
top-level search. No restart should be necessary. `--generate-only` creates the
configured source without installing it or touching the running BTT instance.

`plugins/DotfilesDirectorySearch.swift` is the source; `generated-plugins/` holds
ignored generated output containing the settings for this machine. Other
Launcher instances are unaffected. Per-directory shortcut overrides are not used.
Loading the ungenerated source or invalid settings disables Directory Search
with a diagnostic message instead of crashing the BTT host.

### Adding plugins

Put standalone Swift plugin sources in `.bettertouchtool/plugins/` and run
`bin/update-bettertouchtool`. Every regular `.swift` file directly in that
directory is staged in `generated-plugins/`, type-checked independently against
the installed BTT header, and copied to
`~/Library/Application Support/BetterTouchTool/Plugins/` under its original
filename. All plugins must pass validation before the preset or any plugin is
installed. The directory-search configuration placeholder is filled during
generation; other sources are copied unchanged.

Accept BTT's **Compile & Load** and **Load** prompts for new or changed plugins.
Unchanged files are not replaced, avoiding unnecessary reload prompts.
`--generate-only` stages the sources without installing or compiling them.
Keep plugin filenames and their `BTT-Plugin-Identifier` comments stable.

The included Code Launcher adds Launcher results; Copy Path / URL is an action
that must be assigned to a shortcut or other trigger in BTT. Installing an action
plugin does not automatically choose a keyboard binding for it.

Copy Path / URL is locally patched for Firefox: it reads the nested address-bar
combo box or page URL through Accessibility, rather than relying on the gallery
version's direct-text-field AppleScript lookup. It supports hidden schemes and
Firefox internal URLs, avoids scanning page form fields, and logs lookup failures
without replacing the clipboard. Preserve this patch when updating the gallery source.
Author/source attribution, local changes, and upstream license notices are recorded
in [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) and `licenses/`.

The updater does not uninstall plugins removed from the repository. Remove an
unwanted plugin through BTT's Plugin Manager (and remove its repo source to
prevent reinstallation).

## Main shortcuts

`Hyper` is Caps Lock held as Control+Option+Command. Tapping Caps Lock sends
Escape, matching the Karabiner configuration.

| Shortcut | Action |
| --- | --- |
| Command+Space | Toggle BetterTouchTool Launcher (Alfred replacement) |
| Hyper+, / . / E | System Settings / Finder / Emacs |
| Hyper+M / N / B / C | Mail / Outlook / Messages / Calendar |
| Hyper+P / F / T | 1Password / Firefox / Terminal |
| Hyper+U / Y / W / R | Microsoft To Do / Teams / Word / Excel |
| Hyper+J / H | Jump Desktop / Cisco AnyConnect |
| Hyper+S / K / G | Safari / Google Chrome / ChatGPT |
| Hyper+L / O / X | Preview / Obsidian / Visual Studio Code |
| Hyper+arrows | Left, right, top, or bottom half |
| Hyper+Shift+H/J/K/L | Make the focused window thinner/taller/shorter/wider |
| Hyper+= / Hyper+- | Widen / narrow the focused window |
| Hyper+Shift+= / Hyper+Shift+- | Make the focused window taller / shorter |
| Hyper+Z | Restore its previous frame |
| Hyper+; | Center the focused window |
| Hyper+' | Arrange four visible windows |
| Hyper+Q | Toggle a system `caffeinate` process |
| Hyper+Shift+T | Toggle dark mode |
| Hyper+V | Type clipboard text into paste-blocking fields |
| Hyper+Shift+C | Copy active browser URL, Finder selection path, or document path |
| Hyper+/ | Show the compact shortcut cheat sheet |
| Hyper+Shift+, or Hyper+` | Open BetterTouchTool settings |
| Hyper+Shift+R | Restart BetterTouchTool |

The Karabiner Emacs and Bash editing bindings are included globally with the
same terminal/editor/remote-desktop exclusions, plus explicit Visual Studio
Code, Microsoft Office, and Eclipse variants. The duplicated Karabiner rule
sets are intentionally emitted only once.

Jump Desktop and its web-session helper contain disabled app-specific overrides
for ordinary editing shortcuts and key sequences. This gives remote Windows
sessions the original events for chords such as Control+N and Control+P, while
Caps Lock, Hyper, and Hyper+Shift shortcuts remain active.

The Karabiner Fn mappings are preserved: Fn+F3 Mission Control, Fn+F4 Launchpad,
Fn+F5/F6 keyboard illumination, and Fn+F9 next track.

## Intentional modernization

- BetterTouchTool's Launcher supplies application, file, web, calculation,
  clipboard, and action search. The repository contains no Alfred preferences
  or workflows to migrate beyond its installation entry.
- BetterTouchTool's continuous window snapping replaces Hammerspoon's manual
  "snap to 18x18 grid" commands. Hyper+; now centers one window and Hyper+'
  arranges four. Hyper+H/J/K/L are reserved for the requested app launchers.
- Incremental resizing changes the current dimension by 1/18 (5.56%) rather
  than one absolute screen-grid cell. This behaves more consistently across
  mixed-DPI displays.
- Hammerspoon-only console/reload/preferences commands now open or restart
  BetterTouchTool.

The old source files are retained as migration reference. Do not run the old
tools at the same time as this preset; they would register overlapping hotkeys.

If shortcuts appear in BTT but do not fire, verify that BetterTouchTool has both
Accessibility and Input Monitoring permission, then quit and reopen it. App
launcher actions use absolute `.app` paths because `BTTLaunchPath` does not
resolve bundle identifiers.
