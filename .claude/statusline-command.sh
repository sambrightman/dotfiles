#!/bin/bash
# Status line converted from PS1:
# [\u@\h \W$(__git_ps1 " (%s)")]
# followed by the model, the context used, the prompt cache's state and
# the usage limits.
input=$(cat)
now=$(date +%s)

until_reset() {  # epoch seconds -> "42m", "2h 10m", "2h", "3d 4h" or "3d"
  local left=$(( $1 - now ))
  [ "$left" -le 0 ] && { echo "now"; return; }
  if [ "$left" -ge 86400 ]; then
    local hours=$((left % 86400 / 3600))
    [ "$hours" -eq 0 ] && echo "$((left / 86400))d" || echo "$((left / 86400))d ${hours}h"
  elif [ "$left" -ge 3600 ]; then
    local mins=$((left % 3600 / 60))
    [ "$mins" -eq 0 ] && echo "$((left / 3600))h" || echo "$((left / 3600))h ${mins}m"
  else echo "$(( (left + 59) / 60 ))m"; fi
}

# Colours. The reset also ends bold.
dim=$'\033[2m'; bold=$'\033[1m'; reset=$'\033[0m'
red=$'\033[31m'; green=$'\033[32m'; yellow=$'\033[33m'; blue=$'\033[34m'
magenta=$'\033[35m'; cyan=$'\033[36m'

cwd=$(echo "$input" | jq -r '.workspace.current_dir // .cwd')

# --- The prompt part: [user@host dir (branch*+)] ---------------------------
branch=$(git -C "$cwd" --no-optional-locks symbolic-ref --short HEAD 2>/dev/null \
  || git -C "$cwd" --no-optional-locks rev-parse --short HEAD 2>/dev/null)
# The flags as __git_ps1 writes them with every GIT_PS1_SHOW* option on:
# * unstaged, + staged, $ stashed, % untracked, after a space; then the
# upstream right after: = level, < behind, > ahead, <> diverged.
git_part=""
if [ -n "$branch" ]; then
  flags=""
  git -C "$cwd" --no-optional-locks diff --quiet 2>/dev/null || flags="*"
  git -C "$cwd" --no-optional-locks diff --cached --quiet 2>/dev/null || flags="${flags}+"
  [ -n "$(git -C "$cwd" --no-optional-locks stash list 2>/dev/null | head -1)" ] && flags="${flags}\$"
  [ -n "$(git -C "$cwd" --no-optional-locks ls-files --others --exclude-standard 2>/dev/null | head -1)" ] && flags="${flags}%"
  upstream=""
  counts=$(git -C "$cwd" --no-optional-locks rev-list --left-right --count '@{upstream}...HEAD' 2>/dev/null)
  if [ -n "$counts" ]; then
    behind=${counts%%[[:space:]]*}; ahead=${counts##*[[:space:]]}
    if [ "$behind" -eq 0 ] && [ "$ahead" -eq 0 ]; then upstream="="
    elif [ "$behind" -eq 0 ]; then upstream=">"
    elif [ "$ahead" -eq 0 ]; then upstream="<"
    else upstream="<>"; fi
  fi
  git_part=" ${magenta}(${branch}${red}${flags:+ $flags}${yellow}${upstream}${magenta})${reset}"
fi
prompt="${dim}[${reset}${green}$(whoami)@$(hostname -s)${reset} ${bold}${blue}$(basename "$cwd")${reset}${git_part}${dim}]${reset}"

# --- Model ------------------------------------------------------------------
model=$(echo "$input" | jq -r '.model.display_name // empty')
model_part=""
[ -n "$model" ] && model_part=" ${cyan}${model}${reset}"

# --- Context: used/size and a percentage, coloured by how full it is ---------
# Tokens as "75k" below a million, "1.2M" above. The percentage is the one
# Claude Code gives, or worked out from the token counts on older versions.
# Claude Code's is of the auto-compact window (/autocompact), which it does
# not pass; context_window_size is the model's full window. So the size is
# the first of these within a point of the percentage: the one configured,
# the known "auto" default, the full window. If none is, it is worked back
# from the percentage to the nearest 1% of the full window, as "~500k".
# Seeing that "~" in ordinary sessions means "auto" has probably changed:
# check with /autocompact and update auto_window. It is also right for
# --autocompact, managed settings, or a window raised for one conversation.
auto_window=400000
model_id=$(echo "$input" | jq -r '.model.id // empty | sub("\\[1m\\]$"; "")')
project=$(echo "$input" | jq -r '.workspace.project_dir // .cwd')
configured=$CLAUDE_CODE_AUTO_COMPACT_WINDOW
for settings in "$project/.claude/settings.local.json" "$project/.claude/settings.json" ~/.claude/settings.json; do
  [ -z "$configured" ] && [ -f "$settings" ] && configured=$(jq -r --arg id "$model_id" \
    '.modelSettings[$id].autoCompactWindow // .autoCompactWindow // empty' "$settings" 2>/dev/null)
done
case $configured in
  *[kK]) configured=${configured%?}000 ;;
  *[mM]) configured=${configured%?}000000 ;;
esac
[[ $configured =~ ^[1-9][0-9]*$ ]] || configured=0  # unset, or "auto"
read -r used size pct < <(echo "$input" | jq -r --argjson configured "$configured" --argjson auto "$auto_window" '
  def k: if . >= 1000000 then ((. / 100000 | floor) / 10 | tostring) + "M"
         elif . >= 1000 then ((. / 1000 | round) | tostring) + "k"
         else tostring end;
  .context_window as $c
  | ($c.total_input_tokens
     // (($c.current_usage // {}) | ((.input_tokens // 0) + (.cache_creation_input_tokens // 0) + (.cache_read_input_tokens // 0)))) as $used
  | ($c.context_window_size // 0) as $size
  | ($c.used_percentage // (if $size > 0 then $used * 100 / $size else null end)) as $pct
  | ($c.used_percentage // null | if . == null then null else round end) as $p
  | (if $p == null then (if $size > 0 then ($size | k) else "?" end)
     else ([$configured, $auto, $size | select(. > 0) | if $size > 0 then [., $size] | min else . end]
           | map(select(($used * 100 / . - $p | fabs) < 1)) | first) as $known
       | (if $size > 0 then $size / 100 else 10000 end) as $step
       | if $known then ($known | k)
         elif $p > 0 then "~" + ($used * 100 / $p / $step | round * $step | k)
         else "?" end
     end) as $window
  | if $c == null then empty
    else [($used | k), $window, (if $pct == null then "?" else ($pct | round | tostring) end)] | join(" ")
    end' 2>/dev/null)
context_part=""
if [ -n "$pct" ]; then
  colour=$green
  if [ "$pct" = "?" ]; then colour=$dim
  elif [ "$pct" -ge 90 ]; then colour=$red
  elif [ "$pct" -ge 70 ]; then colour=$yellow
  fi
  context_part=" ${dim}·${reset} ${colour}${used}/${size} ${pct}%${reset}"
fi

# --- Prompt cache: warm or cold, its lifetime, time left and hit ratio ------
# Absent until the first reply. "warm" is green while the cached prefix is
# within its lifetime, "cold" red once it has lapsed; the hit ratio is
# cache reads as a share of all input tokens this session.
read -r warm observed ttl expires ratio < <(echo "$input" | jq -r --argjson now "$now" '
  .prompt_cache // empty
  | [(.warm | tostring), (.caching_observed | tostring), (.ttl // "-"),
     (if .expires_at == null then "-" else (((.expires_at - $now) / 60) | ceil | tostring) end),
     (if .hit_ratio == null then "-" else ((.hit_ratio * 100) | round | tostring) end)]
  | join(" ")' 2>/dev/null)
cache_part=""
if [ -n "$warm" ]; then
  if [ "$observed" != "true" ]; then
    cache_part=" ${dim}· no cache${reset}"
  elif [ "$warm" = "true" ]; then
    # The lifetime (5m or 1h) in front, then the time left: "1h cache
    # warm 42m left", or "1h left" with the whole hour still to run.
    left=""
    [ "$expires" != "-" ] && [ "$expires" -gt 0 ] && left=" $(until_reset $((now + expires * 60))) left"
    cache_part=" ${dim}·${reset} ${dim}${ttl}${reset} ${green}cache warm${reset}${dim}${left}${reset}"
  else
    cache_part=" ${dim}·${reset} ${dim}${ttl}${reset} ${red}cache cold${reset}"
  fi
  [ "$ratio" != "-" ] && [ -n "$ratio" ] && cache_part="${cache_part}${dim} ${ratio}% hits${reset}"
fi

# --- Usage limits: the 5-hour and 7-day windows, and when each resets -----
# Only claude.ai Pro and Max accounts get them, after the first reply.
# Each is followed by where it would end at the rate it has been used this
# window, "↗104%", and when that passes 100% with more than a tenth of the
# window still to go, how long it would then be locked out before the
# reset, in red: "(-1h 20m)". No projection in a window's first twentieth, when
# a few minutes' use would say too much.
#
# Claude Code doesn't pass the Fable weekly window, so it comes from the
# claude.ai usage endpoint that /usage reads, with Claude Code's own login.
# The fetch runs in the background at most every two minutes, and the line
# shows what the last one saved, if it is under 15 minutes old.
usage_cache="$HOME/.cache/claude-statusline/usage.json"
if echo "$input" | jq -e '.rate_limits' >/dev/null 2>&1; then
  stamp="$usage_cache.fetched"
  if [ ! -f "$stamp" ] || [ $((now - $(stat -f %m "$stamp"))) -ge 120 ]; then
    mkdir -p "${usage_cache%/*}" && touch "$stamp"
    ( token=$(security find-generic-password -s "Claude Code-credentials" -w \
        | jq -r '.claudeAiOauth.accessToken // empty') && [ -n "$token" ] \
      && curl -sf -m 15 https://api.anthropic.com/api/oauth/usage \
        -H "Authorization: Bearer $token" -H "anthropic-beta: oauth-2025-04-20" \
        -o "$usage_cache.$$" \
      && mv "$usage_cache.$$" "$usage_cache"; rm -f "$usage_cache.$$" ) >/dev/null 2>&1 &
  fi
  if [ -f "$usage_cache" ] && [ $((now - $(stat -f %m "$usage_cache"))) -lt 900 ]; then
    usage=$(jq -c . "$usage_cache" 2>/dev/null)
  fi
fi
percent_colour() {  # percentage -> its colour
  if [ "$1" -ge 90 ]; then echo "$red"; elif [ "$1" -ge 70 ]; then echo "$yellow"; else echo "$green"; fi
}
limits_part=""
while read -r label used resets projected out; do
  [ -z "$label" ] && continue
  when=""
  [ "$resets" != "-" ] && when="${dim} ↻$(until_reset "$resets")${reset}"
  projection=""
  if [ "$projected" != "-" ] && [ "$projected" -gt "$used" ]; then
    projection=" $(percent_colour "$projected")↗${projected}%${reset}"
  fi
  [ "$out" != "-" ] && projection+=" ${red}(-$(until_reset $((now + out))))${reset}"
  limits_part+=" ${dim}·${reset} $(percent_colour "$used")${label} ${used}%${reset}${projection}${when}"
done < <(echo "$input" | jq -r --argjson now "$now" --argjson usage "${usage:-null}" '
  (.rate_limits // {}) as $limits
  | ([["5h", 18000, $limits.five_hour], ["7d", 604800, $limits.seven_day]][]
     | select(.[2] != null) | {label: .[0], window: .[1], used: .[2].used_percentage, resets: .[2].resets_at}),
    ($usage.limits // [] | .[]
     | select(.kind == "weekly_scoped" and .scope.model.display_name == "Fable")
     | {label: "Fable", window: 604800, used: .percent,
        resets: (.resets_at | sub("\\.[0-9]+"; "") | sub("\\+00:00$"; "Z") | fromdateiso8601)}
     | select(.resets > $now))
  | .window as $window
  | (.used // 0) as $used
  | .resets as $reset
  | (if $reset == null then null else $window - ($reset - $now) end) as $elapsed
  | (if $elapsed != null and $elapsed >= $window / 20 and $used > 0
     then $used / $elapsed else null end) as $rate
  | (if $rate == null then null else $used + $rate * ($reset - $now) end) as $projected
  | (if $projected != null and $projected > 100
     then $reset - ($now + (100 - $used) / $rate) else null end) as $out
  | [.label,
     ($used | round | tostring),
     ($reset // "-" | tostring),
     (if $projected == null then "-" else ($projected | round | tostring) end),
     (if $out != null and $out > $window / 10 then ($out | floor | tostring) else "-" end)]
  | join(" ")' 2>/dev/null)

# --- Plan renewal, and in the last week before it the last day to cancel ----
# The day of the month, kept out of this repository in renewal_file and set
# by hand from the claude.ai billing page: no endpoint that Claude Code's
# login reaches gives it. Until the file exists, subscribers are shown how to
# make it, as a status line cannot ask; an empty file shows nothing.
# The terms want cancellation 24 hours before the last day of the period,
# which is the day before renewal: two days ahead. "✗ ≤13th" is that day.
# Yellow in the week before renewal, red on the last day to cancel, else green.
renewal_file="$HOME/.config/claude-statusline/renewal-day"
renewal_day=$(cat "$renewal_file" 2>/dev/null)
ordinal() {  # day of the month -> "1st", "2nd", "3rd", "4th"
  case $1 in
    1|21|31) echo "${1}st" ;;
    2|22) echo "${1}nd" ;;
    3|23) echo "${1}rd" ;;
    *) echo "${1}th" ;;
  esac
}
renewal() {  # epoch seconds -> "£ ↻15th Dec, ✗ ≤13th", or nothing
  [[ $renewal_day =~ ^([1-9]|[12][0-9]|3[01])$ ]] || return
  local first last day due left
  # Noon throughout, so that a clock change can't move the day.
  local today=$(date -j -r "$1" -v12H -v0M -v0S +%s)
  for months in 0 1; do
    first=$(date -j -r "$today" -v1d -v+${months}m +%s)
    last=$(date -j -r "$first" -v+1m -v-1d +%-d)
    day=$(( renewal_day < last ? renewal_day : last ))
    due=$(date -j -r "$first" -v${day}d +%s)
    [ "$due" -ge "$today" ] && break
  done
  left=$(( (due - today + 43200) / 86400 ))
  if [ "$left" -eq 0 ]; then echo "${green}£ ↻today"
  elif [ "$left" -eq 1 ]; then echo "${green}£ ↻tomorrow"
  elif [ "$left" -gt 7 ]; then echo "${green}£ ↻$(ordinal "$day") $(date -j -r "$due" +%b)"
  elif [ "$left" -eq 2 ]; then echo "${red}£ ↻$(ordinal "$day") $(date -j -r "$due" +%b), ✗ today"
  else echo "${yellow}£ ↻$(ordinal "$day") $(date -j -r "$due" +%b), ✗ ≤$(ordinal "$(date -j -r "$due" -v-2d +%-d)")"; fi
}
renewal_part=$(renewal "$now")
if [ ! -f "$renewal_file" ] && echo "$input" | jq -e '.rate_limits' >/dev/null 2>&1; then
  renewal_part="${red}£ ↻? echo DAY > ${renewal_file/#$HOME/\~}"
fi
[ -n "$renewal_part" ] && renewal_part=" ${dim}·${reset} ${renewal_part}${reset}"

# No nyan cat: Claude Code lays the status line out cell by cell and keeps
# only colours and links from the script's output, so a picture cannot be
# shown, and a text cat was not wanted.

printf '%s%s%s%s%s%s\n' "$prompt" "$model_part" "$context_part" "$cache_part" "$limits_part" "$renewal_part"

# --- Second line: GitHub, Xcode Cloud, TestFlight and the App Store ---------
# From a cache that statusline-services.py refreshes in the background, so
# this never waits on the network; nothing is printed outside such a project.
python3 ~/.claude/statusline-services.py "$cwd" 2>/dev/null

# --- Third line: a cargo-mutants run in this directory ----------------------
# While one runs (no end time yet) and for 10 minutes after it ends: how
# many of how many, caught, missed, timeouts, the time taken, and the mutant
# last finished. A run killed midway is dropped once its file goes 15
# minutes without a write. Costs one stat outside a run. outcomes.json's
# total_mutants counts those done so far; the plan is mutants.json.
outcomes="$cwd/mutants.out/outcomes.json"
if [ -f "$outcomes" ]; then
  written=$(stat -f %m "$outcomes" 2>/dev/null || stat -c %Y "$outcomes" 2>/dev/null)
  if [ -n "$written" ] && [ $((now - written)) -lt 900 ]; then
    planned=$(jq length "$cwd/mutants.out/mutants.json" 2>/dev/null)
    jq -r --argjson now "$now" --argjson written "$written" --arg planned "${planned:-?}" \
      --arg dim "$dim" --arg reset "$reset" --arg red "$red" --arg green "$green" \
      --arg yellow "$yellow" --arg bold "$bold" '
      def secs: sub("\\.[0-9]+Z$"; "Z") | fromdate;
      def dur: if . >= 3600 then "\(. / 3600 | floor)h \(. % 3600 / 60 | floor)m"
               elif . >= 60 then "\(. / 60 | floor)m" else "\(. | floor)s" end;
      (.end_time == null) as $running
      | select($running or ($now - $written) < 600)
      | (.outcomes | map(select(.scenario | type == "object")) | length) as $done
      | (.start_time | secs) as $start
      | ((if $running then $now else (.end_time | secs) end) - $start) as $took
      | (.outcomes | map(select(.scenario | type == "object")) | last
         | .scenario.Mutant | "\(.file | split("/") | last) \(.function.function_name // "")") as $last
      | [ "\($bold)mutants\($reset) \($done)/\($planned)\(if $running then "" else " done" end)",
          "\($green)\(.caught) caught\($reset)",
          (if .missed > 0 then "\($red)\(.missed) missed\($reset)" else "0 missed" end),
          (if .timeout > 0 then "\($yellow)\(.timeout) timeout\($reset)" else empty end),
          "\($dim)\($took | dur)\($reset)",
          (if $running and $last != null then "\($dim)last: \($last)\($reset)" else empty end)
        ] | join(" \($dim)·\($reset) ")' "$outcomes" 2>/dev/null
  fi
fi
