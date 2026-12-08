#!/usr/bin/env bash
label="com.mnewt.bettertouchtool.caffeinate"
service="gui/${UID}/$label"
indicator_label="com.mnewt.bettertouchtool.caffeinate-indicator"
indicator_service="gui/${UID}/$indicator_label"
indicator_binary="$1"
if /bin/launchctl print "$service" >/dev/null 2>&1; then
  /bin/launchctl remove "$label"
  /bin/launchctl remove "$indicator_label" >/dev/null 2>&1 || true
  osascript -e 'display notification "Sleep enabled" with title "BetterTouchTool"'
else
  /bin/launchctl submit -l "$label" -- /usr/bin/caffeinate -dimsu
  if /bin/launchctl print "$service" >/dev/null 2>&1; then
    /bin/launchctl remove "$indicator_label" >/dev/null 2>&1 || true
    /bin/launchctl submit -l "$indicator_label" -- "$indicator_binary"
    if /bin/launchctl print "$indicator_service" >/dev/null 2>&1; then
      osascript -e 'display notification "Sleep disabled" with title "BetterTouchTool"'
    else
      osascript -e 'display notification "Sleep disabled, but indicator failed" with title "BetterTouchTool"'
    fi
  else
    osascript -e 'display notification "Could not start caffeinate" with title "BetterTouchTool"'
    exit 1
  fi
fi
