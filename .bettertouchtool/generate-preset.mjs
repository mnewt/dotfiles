#!/usr/bin/env node

import { createHash } from "node:crypto";
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { homedir } from "node:os";

import config from "./config.mjs";

const here = dirname(fileURLToPath(import.meta.url));
const output = resolve(here, "dotfiles-unified.bttpreset");

const MOD = {
  shift: 131072,
  control: 262144,
  option: 524288,
  command: 1048576,
  fn: 8388608,
};

const KEY = {
  a: 0, s: 1, d: 2, f: 3, h: 4, g: 5, z: 6, x: 7, c: 8, v: 9,
  b: 11, q: 12, w: 13, e: 14, r: 15, y: 16, t: 17, equal: 24, minus: 27,
  closeBracket: 30, o: 31, u: 32, openBracket: 33, i: 34, p: 35,
  return: 36, l: 37, j: 38, quote: 39, k: 40, semicolon: 41, slash: 44,
  n: 45, m: 46, period: 47, tab: 48, space: 49, backtick: 50, backspace: 51,
  escape: 53, capsLock: 57, f5: 96, f6: 97, f3: 99, f9: 101, f4: 118,
  home: 115, pageUp: 116, forwardDelete: 117, end: 119, pageDown: 121,
  left: 123, right: 124, down: 125, up: 126, comma: 43,
};

const LAYOUT_CHAR = {
  0: "a", 1: "s", 2: "d", 3: "f", 4: "h", 5: "g", 6: "z", 7: "x",
  8: "c", 9: "v", 11: "b", 12: "q", 13: "w", 14: "e", 15: "r",
  16: "y", 17: "t", 24: "=", 27: "-", 30: "]", 31: "o", 32: "u",
  33: "[", 34: "i", 35: "p", 36: "RETURN", 37: "l", 38: "j", 39: "'",
  40: "k", 41: ";", 43: ",", 44: "/", 45: "n", 46: "m", 47: ".",
  48: "TAB", 49: "SPACE", 50: "`", 51: "DELETE", 53: "ESCAPE",
  96: "F5", 97: "F6", 99: "F3", 101: "F9", 118: "F4",
  115: "HOME", 116: "PAGEUP", 117: "FORWARDDELETE", 119: "END",
  121: "PAGEDOWN", 123: "LEFT", 124: "RIGHT", 125: "DOWN", 126: "UP",
};

const ACTION_KEY = {
  shift: 56,
  control: 59,
  option: 58,
  command: 55,
  fn: 63,
};

const HYPER = MOD.control | MOD.option | MOD.command;

function uuid(seed) {
  const h = createHash("sha256").update(`dotfiles-btt:${seed}`).digest("hex").slice(0, 32).split("");
  h[12] = "5";
  h[16] = ((parseInt(h[16], 16) & 3) | 8).toString(16);
  const value = h.join("").toUpperCase();
  return `${value.slice(0, 8)}-${value.slice(8, 12)}-${value.slice(12, 16)}-${value.slice(16, 20)}-${value.slice(20)}`;
}

function action(type, extra = {}) {
  return { BTTPredefinedActionType: type, ...extra };
}

function send(shortcut) {
  return action(264, { BTTShortcutToSend: shortcut });
}

function launch(applicationPath) {
  return action(49, { BTTLaunchPath: applicationPath });
}

function advancedModifierFlags(modifierFlags) {
  let flags = modifierFlags;
  if (modifierFlags & MOD.shift) flags += 2;
  if (modifierFlags & MOD.command) flags += 8;
  if (modifierFlags & MOD.option) flags += 32;
  if (modifierFlags & MOD.control) flags += 8192;
  return String(flags);
}

function shortcut(name, keyCode, modifierFlags, actions, group = "global") {
  return {
    BTTTriggerType: 0,
    BTTTriggerClass: "BTTTriggerTypeKeyboardShortcut",
    BTTTriggerTypeDescription: name,
    BTTGestureNotes: name,
    BTTNotesInsteadOfDescription: 1,
    BTTUUID: uuid(`${group}:${name}:${keyCode}:${modifierFlags}`),
    BTTEnabled: 1,
    BTTEnabled2: 1,
    BTTTriggerOnDown: 1,
    BTTShortcutKeyCode: keyCode,
    BTTShortcutModifierKeys: modifierFlags,
    BTTLayoutIndependentChar: LAYOUT_CHAR[keyCode] ?? "",
    BTTShortcutAdvancedModifierKeys: advancedModifierFlags(modifierFlags),
    BTTAdditionalConfiguration: advancedModifierFlags(modifierFlags),
    BTTShortcutScope: 0,
    BTTAutoAdaptToKeyboardLayout: 0,
    BTTActionsToExecute: Array.isArray(actions) ? actions : [actions],
  };
}

function actionShortcut(modifiers, keyCode) {
  const codes = modifiers.map((modifier) => ACTION_KEY[modifier]).sort((a, b) => b - a);
  return [...codes, keyCode].join(",");
}

function modifiersPowerSet(optional) {
  return optional.reduce(
    (sets, modifier) => [...sets, ...sets.map((set) => [...set, modifier])],
    [[]],
  );
}

function flags(modifiers) {
  return modifiers.reduce((sum, modifier) => sum | MOD[modifier], 0);
}

function remapShortcuts(name, fromKey, mandatory, optional, to, group = "global") {
  return modifiersPowerSet(optional).map((extras) => {
    const inputModifiers = [...mandatory, ...extras];
    const output = to.map((step) => actionShortcut([...extras, ...(step.modifiers ?? [])], step.key));
    return shortcut(
      `${name}${extras.length ? ` (${extras.join("+")} held)` : ""}`,
      fromKey,
      flags(inputModifiers),
      output.map(send),
      group,
    );
  });
}

const excludedBundlePatterns = config.editing.excludedBundlePatterns;
for (const pattern of excludedBundlePatterns) new RegExp(pattern);

function conditionalRemapAction(passThrough, replacement) {
  const source = `
(async () => {
  const bundleID = String(await callBTT("get_string_variable", { variable_name: "BTTActiveAppBundleIdentifier" }) || "");
  const excluded = ${JSON.stringify(excludedBundlePatterns)}.some((pattern) => new RegExp(pattern).test(bundleID));
  const shortcuts = excluded ? ${JSON.stringify(passThrough)} : ${JSON.stringify(replacement)};
  for (const value of shortcuts) {
    await callBTT("trigger_action", { json: JSON.stringify({ BTTPredefinedActionType: 264, BTTShortcutToSend: value }) });
  }
  returnToBTT("");
})();`.trim();
  return action(281, {
    BTTAdditionalActionData: {
      BTTScriptType: 3,
      BTTAppleScriptUsePath: false,
      BTTScriptLocation: 0,
      BTTAppleScriptRunInBackground: true,
      BTTAppleScriptString: source,
    },
  });
}

function conditionalRemapShortcuts(name, fromKey, mandatory, optional, to) {
  return modifiersPowerSet(optional).map((extras) => {
    const inputModifiers = [...mandatory, ...extras];
    const passThrough = [actionShortcut(inputModifiers, fromKey)];
    const replacement = to.map((step) => actionShortcut([...extras, ...(step.modifiers ?? [])], step.key));
    return shortcut(
      `${name}${extras.length ? ` (${extras.join("+")} held)` : ""}`,
      fromKey,
      flags(inputModifiers),
      conditionalRemapAction(passThrough, replacement),
      "emacs-global",
    );
  });
}

function moveResize(name, config) {
  return action(251, {
    BTTActionMoveResizeName: name,
    BTTActionMoveResizeConfig: JSON.stringify({
      BTTMoveResizeVersion: 3,
      BTTActiveOrHoveredWindow: 0,
      BTTScreensToMove: 0,
      BTTOriginDisplay: 1,
      BTTUseVisibleFrame: 1,
      BTTConstrainToScreen: 1,
      ...config,
    }),
  });
}

function stepResize(name, axis, amount) {
  return moveResize(name, {
    BTTChangeXOrigin: 0,
    BTTChangeYOrigin: 0,
    BTTChangeWindowWidth: axis === "width" ? 1 : 0,
    BTTChangeWindowHeight: axis === "height" ? 1 : 0,
    ...(axis === "width"
      ? { BTTChangeWidthRelative: 3, BTTAddToWidth: amount, BTTWidthChangeUnit: 1 }
      : { BTTChangeHeightRelative: 3, BTTAddToHeight: amount, BTTHeightChangeUnit: 1 }),
  });
}

function caffeinateToggleAction() {
  // Keep shell logic independently readable; embed it so the preset has no runtime script dependency.
  const script = readFileSync(resolve(here, "toggle-caffeinate.sh"), "utf8");
  const binary = resolve(here, "caffeinate-indicator");
  return action(206, {
    BTTShellTaskActionConfig: "/bin/bash:::-c:::-:::",
    BTTShellTaskActionScript: `set -- ${shellQuote(binary)}\n${script}`,
  });
}

function shellQuote(value) {
  return "'" + value.replaceAll("'", "'\\''") + "'";
}

function keySequence(name, secondKey, replacement, releaseControlBetween = false) {
  const event = (character, keyCode, down, time) => ({
    BTTKEYCharacter: character,
    BTTKEYCode: keyCode,
    ...(down ? { BTTKEYDown: 1, BTTKEYOrderRelevant: 1 } : {}),
    BTTKEYRequired: 1,
    BTTKEYTime: time,
  });
  const mixed = releaseControlBetween
    ? [
        event("⌃", 59, true, 0), event("x", KEY.x, true, 1), event("x", KEY.x, false, 2), event("⌃", 59, false, 3),
        event("⌃", 59, true, 4), event(secondKey, KEY[secondKey], true, 5), event(secondKey, KEY[secondKey], false, 6), event("⌃", 59, false, 7),
      ]
    : [
        event("⌃", 59, true, 0), event("x", KEY.x, true, 1), event("x", KEY.x, false, 2),
        event(secondKey, KEY[secondKey], true, 3), event(secondKey, KEY[secondKey], false, 4), event("⌃", 59, false, 5),
      ];
  return {
    BTTTriggerType: 624,
    BTTTriggerClass: "BTTTriggerTypeKeySequence",
    BTTTriggerTypeDescription: name,
    BTTGestureNotes: name,
    BTTNotesInsteadOfDescription: 1,
    BTTUUID: uuid(`sequence:${name}:${releaseControlBetween ? "released" : "held"}`),
    BTTEnabled: 1,
    BTTEnabled2: 1,
    BTTKeySequence: {
      BTTAllowRetrigger: 1,
      BTTKeySequenceAllowContinueFor: 0.8,
      BTTPauseBetween: 0.8,
      BTTKeyCount: mixed.length,
      BTTKeySequenceDownKeys: mixed.filter((item) => item.BTTKEYDown === 1),
      BTTKeySequenceMixedKeys: mixed,
      BTTKeySequenceUpKeys: mixed.filter((item) => item.BTTKEYDown !== 1),
    },
    BTTActionsToExecute: [conditionalRemapAction([], [replacement])],
  };
}

const global = [];

const capsLockHyper = shortcut("Caps Lock: Hyper; tap for Escape", KEY.capsLock, 0, {
  ...action(293, {
    BTTAdditionalActionData: { BTTActionHyperkeyExcludeShift: true },
    BTTActionHyperkeyExcludeShift: "1",
  }),
  BTTActionCategory: 0,
});
// BTT's shortcut recorder represents Caps Lock as its special key code 1004,
// not the raw macOS virtual key code 57 used by ordinary keyboard shortcuts.
capsLockHyper.BTTShortcutKeyCode = 1004;
capsLockHyper.BTTShortcutKeyboardType = 2302;
capsLockHyper.BTTActionCategoryHyperKeyRelease = [{ ...action(189), BTTActionCategory: 5 }];
global.push(capsLockHyper);

// BTT's numeric action IDs, field names, and legacy descriptions stay in this adapter.
// Descriptions form part of the existing UUID seeds; preserve them during refactors.
const actions = {
  toggleLauncher: { name: "Alfred replacement: toggle BTT Launcher", build: () => action(596, {
    BTTAdditionalActionData: { BTTActionLauncherID: config.launcher.id, BTTActionLauncherShortcut: config.launcher.searchShortcut },
  }) },
  leftHalf: { name: "Window: left half", build: () => action(19) },
  rightHalf: { name: "Window: right half", build: () => action(20) },
  topHalf: { name: "Window: top half", build: () => action(96) },
  bottomHalf: { name: "Window: bottom half", build: () => action(95) },
  maximize: { name: "Window: maximize", build: () => action(21) },
  restore: { name: "Window: restore previous frame", build: () => action(84) },
  center: { name: "Window: center (replaces grid snap)", build: () => action(97) },
  arrangeFour: { name: "Windows: arrange four (replaces snap all)", build: () => action(322) },
  thinnerViaH: { name: "Window: thinner via H", build: () => stepResize("Thinner", "width", -100 / 18) },
  tallerViaJ: { name: "Window: taller via J", build: () => stepResize("Taller", "height", 100 / 18) },
  shorterViaK: { name: "Window: shorter via K", build: () => stepResize("Shorter", "height", -100 / 18) },
  widerViaL: { name: "Window: wider via L", build: () => stepResize("Wider", "width", 100 / 18) },
  widen: { name: "Window: widen 5.56%", build: () => stepResize("Wider", "width", 100 / 18) },
  narrow: { name: "Window: narrow 5.56%", build: () => stepResize("Narrower", "width", -100 / 18) },
  taller: { name: "Window: taller 5.56%", build: () => stepResize("Taller", "height", 100 / 18) },
  shorter: { name: "Window: shorter 5.56%", build: () => stepResize("Shorter", "height", -100 / 18) },
  toggleDarkMode: { name: "System: toggle dark mode", build: () => action(197) },
  restartBTT: { name: "BetterTouchTool: restart", build: () => action(55) },
  openBTTSettings: { name: "BetterTouchTool: open settings", build: () => action(105) },
  openBTTConsole: { name: "BetterTouchTool: open settings (former console)", build: () => action(105) },
  showCheatSheet: { name: "Keyboard: show shortcut cheat sheet", build: () => action(254, {
    BTTAdditionalActionData: {
      BTTActionHUDTitle: "Dotfiles shortcuts",
      BTTActionHUDDetail: "Hyper+letter app launchers  •  Hyper+arrows window halves  •  Hyper+⇧H/J/K/L resize\nHyper+⇧F maximize  •  Hyper+Z restore  •  Hyper+Q caffeinate  •  Hyper+⇧T dark mode",
      BTTActionHUDDuration: 5,
      BTTActionHUDBlur: true,
    },
  }) },
  typeClipboard: { name: "Clipboard: type contents (paste-blocking workaround)", build: () => action(172, {
    BTTAdditionalActionData: {
      BTTScriptType: 0,
      BTTAppleScriptUsePath: false,
      BTTScriptLocation: 0,
      BTTAppleScriptRunInBackground: false,
      BTTAppleScriptString: "set clipText to the clipboard as text\ntell application \"System Events\" to keystroke clipText",
    },
  }) },
  copyPath: { name: "Clipboard: copy active path or URL", build: () => action(280, {
    BTTGenericActionConfig2: "com.bttuserplugin.swift.copypathaction",
  }) },
  toggleCaffeinate: { name: "System: toggle caffeinate", build: () => caffeinateToggleAction() },
  missionControl: { name: "Fn+F3: Mission Control", build: () => action(7) },
  launchpad: { name: "Fn+F4: Launchpad", build: () => action(115) },
  keyboardLightDown: { name: "Fn+F5: keyboard illumination down", build: () => action(32) },
  keyboardLightUp: { name: "Fn+F6: keyboard illumination up", build: () => action(31) },
  nextTrack: { name: "Fn+F9: next track", build: () => action(27) },
};

const modifierAliases = { cmd: "command", ctrl: "control" };
const keyAliases = {",":"comma",".":"period","=":"equal","-":"minus","'":"quote",";":"semicolon","`":"backtick","/":"slash"};
function parseShortcut(value) {
  if (typeof value !== "string") throw new Error("Shortcut must be a string");
  const parts = value.split("+");
  const keyName = parts.pop();
  const key = KEY[keyAliases[keyName] ?? keyName];
  if (!Number.isInteger(key)) throw new Error(`Unknown key in shortcut: ${value}`);
  const modifiers = parts.flatMap(part => part === "hyper"
    ? ["control", "option", "command"] : [modifierAliases[part] ?? part]);
  if (modifiers.some(mod => !(mod in MOD))) throw new Error(`Unknown modifier in shortcut: ${value}`);
  if (new Set(modifiers).size !== modifiers.length) throw new Error(`Repeated modifier in shortcut: ${value}`);
  return { key, modifiers, flags: flags(modifiers) };
}
function compileBinding(chord, id) {
  const definition = actions[id];
  if (!Object.hasOwn(actions, id)) throw new Error(`Unknown action: ${id}`);
  const input = parseShortcut(chord);
  return shortcut(definition.name, input.key, input.flags, definition.build());
}
function compileRemap([name, from, optional, output], group = "global", conditional = false) {
  const input = parseShortcut(from);
  for (const modifier of optional) {
    if (!Object.hasOwn(MOD, modifier)) throw new Error(`Unknown optional modifier: ${modifier}`);
  }
  const steps = output.map(value => parseShortcut(value));
  const remap = conditional ? conditionalRemapShortcuts : remapShortcuts;
  return remap(name, input.key, input.modifiers, optional, steps, group);
}

// Order intentionally matches the previous preset, including stable trigger UUIDs.
global.push(compileBinding(config.launcher.shortcut, "toggleLauncher"));
for (const [chord, app] of Object.entries(config.apps)) {
  const input = parseShortcut(chord);
  global.push(shortcut(`Open ${app}`, input.key, input.flags,
    launch(config.appPaths[app] ?? `/Applications/${app}.app`)));
}
for (const [chord, id] of Object.entries(config.bindings)) global.push(compileBinding(chord, id));
for (const [name, secondKey, output] of config.editing.sequences) {
  if (!/^[a-z]$/.test(secondKey)) throw new Error(`Invalid sequence key: ${secondKey}`);
  const target = parseShortcut(output);
  for (const released of [false, true]) {
    global.push(keySequence(name, secondKey, actionShortcut(target.modifiers, target.key), released));
  }
}
for (const mapping of config.editing.generic) global.push(...compileRemap(mapping, "global", true));
for (const mapping of config.editing.globalExtra) {
  global.push(...compileRemap(mapping, "global", mapping[4] !== "always"));
}
const vscode = [...config.editing.generic, ...config.editing.vscodeExtra]
  .flatMap(mapping => compileRemap(mapping, "vscode"));
function officeTriggers(bundle) {
  return config.editing.office.flatMap(mapping => compileRemap(mapping, `office:${bundle}`));
}
const eclipse = config.editing.eclipse.flatMap(mapping => compileRemap(mapping, "eclipse"));

function jumpPassthroughTriggers(bundle) {
  return global
    .filter((trigger) => {
      if (!config.jumpDesktop.passThroughOtherShortcuts) return false;
      if (trigger.BTTTriggerType === 624) return true;
      if (trigger.BTTTriggerType !== 0) return false;

      const isCapsLockHyper = trigger.BTTShortcutKeyCode === 1004;
      const usesHyper = (trigger.BTTShortcutModifierKeys & HYPER) === HYPER;
      return !config.jumpDesktop.keepHyperShortcuts || (!isCapsLockHyper && !usesHyper);
    })
    .map((trigger) => ({
      ...structuredClone(trigger),
      BTTTriggerTypeDescription: `Pass through: ${trigger.BTTTriggerTypeDescription}`,
      BTTGestureNotes: `Pass through in Jump Desktop: ${trigger.BTTGestureNotes}`,
      BTTUUID: uuid(`jump-pass-through:${bundle}:${trigger.BTTUUID}`),
      BTTEnabled: 0,
      BTTEnabled2: 0,
    }));
}

const preset = {
  BTTPresetCreatorNotes: "Generated from this repository. Replaces Hammerspoon, Karabiner-Elements, and the repo's Alfred installation with BetterTouchTool.",
  BTTPresetInfoURL: "https://github.com/mnewt/dotfiles",
  BTTPresetName: "dotfiles-unified",
  BTTPresetColor: "42.000000, 122.000000, 255.000000, 255.000000",
  BTTPresetUUID: uuid("preset"),
  BTTPresetContent: [
    {
      BTTAppBundleIdentifier: "BT.G",
      BTTAppName: "Global",
      BTTAppAutoInvertIcon: 1,
      BTTAppSpecificSettings: { BTTDisableGlobalTriggers: false },
      BTTTriggers: global,
    },
    ...Object.entries(config.jumpDesktop.apps).map(([bundle, name]) => ({
      BTTAppBundleIdentifier: bundle,
      BTTAppName: name,
      BTTAppAutoInvertIcon: 1,
      // Keep Caps Lock / Hyper shortcuts active, while allowing ordinary
      // editing chords and key sequences to reach the remote session intact.
      BTTAppSpecificSettings: { BTTDisableGlobalTriggers: false },
      BTTTriggers: jumpPassthroughTriggers(bundle),
    })),
    {
      BTTAppBundleIdentifier: "com.microsoft.VSCode",
      BTTAppName: "Visual Studio Code",
      BTTAppAutoInvertIcon: 1,
      BTTTriggers: vscode,
    },
    ...config.officeApps.map((bundle) => ({
      BTTAppBundleIdentifier: bundle,
      BTTAppName: bundle.split(".").at(-1),
      BTTAppAutoInvertIcon: 1,
      BTTTriggers: officeTriggers(bundle),
    })),
    {
      BTTAppBundleIdentifier: "org.eclipse.platform.ide",
      BTTAppName: "Eclipse",
      BTTAppAutoInvertIcon: 1,
      BTTTriggers: eclipse,
    },
  ],
  BTTPresetSnapAreas: [],
};

const allTriggers = preset.BTTPresetContent.flatMap((section) => section.BTTTriggers);
const allUUIDs = allTriggers.map((trigger) => trigger.BTTUUID);
if (new Set(allUUIDs).size !== allUUIDs.length) throw new Error("Generated trigger UUIDs are not unique");
for (const section of preset.BTTPresetContent) {
  const keyboardShortcuts = section.BTTTriggers
    .filter((trigger) => trigger.BTTTriggerClass === "BTTTriggerTypeKeyboardShortcut");
  if (keyboardShortcuts.some((trigger) => !Number.isInteger(trigger.BTTShortcutKeyCode))) {
    throw new Error(`Keyboard shortcut without a key code in ${section.BTTAppName}`);
  }
  const chords = keyboardShortcuts
    .map((trigger) => `${trigger.BTTShortcutModifierKeys}:${trigger.BTTShortcutKeyCode}`);
  if (new Set(chords).size !== chords.length) throw new Error(`Duplicate keyboard shortcut in ${section.BTTAppName}`);
}

// Build the single-file BTT plugin from the same human-readable settings.
const directorySettings = config.launcher.directories;
if (!Number.isInteger(directorySettings.maxResults) || directorySettings.maxResults < 1 || directorySettings.maxResults > 100) {
  throw new Error("launcher.directories.maxResults must be between 1 and 100");
}
function directoryPaths(paths) {
  if (!Array.isArray(paths) || paths.some(path => typeof path !== "string" || !(path === "~" || path.startsWith("~/") || path.startsWith("/")))) {
    throw new Error("Directory search paths must be absolute or start with ~/");
  }
  return paths.map(path => path === "~" ? homedir() : path.startsWith("~/") ? resolve(homedir(), path.slice(2)) : resolve(path));
}
const searchFolders = directoryPaths(directorySettings.searchFolders);
if (!searchFolders.length) throw new Error("Specify at least one directory search folder");
const pluginConfiguration = Buffer.from(JSON.stringify({
  launcherID: config.launcher.id,
  searchFolders,
  excludedFolders: directoryPaths(directorySettings.excludedFolders),
  maxResults: directorySettings.maxResults,
})).toString("base64");
const pluginSources = resolve(here, "plugins");
const generatedPlugins = resolve(here, "generated-plugins");
mkdirSync(generatedPlugins, { recursive: true });
for (const entry of readdirSync(pluginSources, { withFileTypes: true })) {
  if (!entry.isFile() || !entry.name.endsWith(".swift")) continue;
  const source = readFileSync(resolve(pluginSources, entry.name), "utf8")
    .replaceAll("__DOTFILES_DIRECTORY_SEARCH_CONFIG__", pluginConfiguration);
  writeFileSync(resolve(generatedPlugins, entry.name), source);
}
writeFileSync(output, `${JSON.stringify(preset, null, 2)}\n`);
console.log(`Wrote ${output}`);
console.log(`${global.length} global, ${vscode.length} VS Code, 4 per Office app, ${eclipse.length} Eclipse triggers`);
