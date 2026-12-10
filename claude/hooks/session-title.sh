#!/usr/bin/env bash
# UserPromptSubmit: set the session title to "yyyy-mm-dd <summary of this session's prompts>".
# Returns at once with the title cached by the previous prompt's summary, then summarizes in a
# detached process for the next prompt, so the title lags one prompt behind.
# The nested `claude -p` would fire this hook again; the env guard and disableAllHooks stop that.
[ -n "$SESSION_TITLE_HOOK" ] && [ "$1" != --bg ] && exit 0
export SESSION_TITLE_HOOK=1

cache_dir="${SESSION_TITLE_CACHE:-$HOME/.cache/claude-session-title}"
mkdir -p "$cache_dir"

if [ "$1" = --bg ]; then
  input=$(cat "$2"); rm -f "$2"
else
  input=$(cat)
fi
session=$(jq -r '.session_id // ""' <<<"$input")
[ -z "$session" ] && exit 0
cache="$cache_dir/$session"

summarize() {
  local transcript prompts summary
  transcript=$(jq -r '.transcript_path // ""' <<<"$input")
  if [ -f "$transcript" ]; then
    prompts=$(jq -r '
      select(.type == "user" and (.isMeta | not) and (.message.content | type) == "string")
      | .message.content
      | select(test("^<(command-|local-command-)") | not)
      | gsub("\\s+"; " ") | .[0:300]' "$transcript" 2>/dev/null | tail -n 10)
  fi
  prompts=$(printf '%s\n%s' "$prompts" "$(jq -r '.prompt // "" | gsub("\\s+"; " ") | .[0:300]' <<<"$input")" | sed '/^\s*$/d')
  [ -z "$prompts" ] && return
  summary=$(printf '%s\n' "$prompts" | timeout 60 claude -p \
    --model haiku \
    --no-session-persistence \
    --disable-slash-commands \
    --strict-mcp-config \
    --settings '{"disableAllHooks":true}' \
    "위는 한 작업 세션에서 사용자가 입력한 프롬프트들이다(오래된 것부터). 이 세션이 무엇을 하는지 한국어 명사구 하나로 요약하라. 40자 이내, 따옴표·마침표·날짜 없이 요약만 출력." \
    2>/dev/null | head -n 1 | jq -Rr 'gsub("\""; "") | .[0:80]')
  [ -n "$summary" ] && printf '%s %s\n' "$(date +%F)" "$summary" > "$cache.tmp" && mv "$cache.tmp" "$cache"
}

if [ "$1" = --bg ]; then
  # One summary per session at a time; a prompt sent while one runs is covered by the next.
  exec 9>"$cache.lock"
  flock -n 9 && summarize
  exit 0
fi

# A new session leaves the hook's process group, so it outlives the hook.
payload=$(mktemp "$cache_dir/.input.XXXXXX")
printf '%s' "$input" > "$payload"
setsid -f bash "$0" --bg "$payload" </dev/null >/dev/null 2>&1

[ -s "$cache" ] && jq -n --arg t "$(cat "$cache")" \
  '{hookSpecificOutput: {hookEventName: "UserPromptSubmit", sessionTitle: $t}}'
exit 0
