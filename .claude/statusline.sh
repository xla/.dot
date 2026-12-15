#!/bin/bash
input=$(cat)

model=$(jq -r '.model.display_name // "?"' <<<"$input")
dir=$(jq -r '.workspace.current_dir // .cwd // ""' <<<"$input")
pct=$(jq -r '.context_window.used_percentage // 0 | floor' <<<"$input")
cost=$(jq -r '.cost.total_cost_usd // 0' <<<"$input")
ms=$(jq -r '.cost.total_duration_ms // 0 | floor' <<<"$input")

branch=$(git -C "$dir" --no-optional-locks branch --show-current 2>/dev/null)

width=10
filled=$(( pct * width / 100 ))
(( filled > width )) && filled=$width
empty=$(( width - filled ))
bar=""
(( filled > 0 )) && bar+=$'\e[38;5;114m'$(printf '█%.0s' $(seq 1 $filled))
(( empty > 0 )) && bar+=$'\e[38;5;22m'$(printf '█%.0s' $(seq 1 $empty))
bar+=$'\e[0m'

secs=$(( ms / 1000 ))
dur="$(( secs / 60 ))m $(( secs % 60 ))s"

cyan=$'\e[36m'; gray=$'\e[90m'; yellow=$'\e[33m'; reset=$'\e[0m'

out="${cyan}[${model}]${reset} ${gray}${dir##*/}"
[ -n "$branch" ] && out+=" | ${branch}"
out+="${reset} ${bar} ${gray}${pct}% |${reset} ${yellow}$(printf '$%.2f' "$cost")${reset} ${gray}| ${dur}${reset}"

printf '%s' "$out"
