#!/usr/bin/env bash

batt_prefix=/sys/class/power_supply

update_slow() {
  date=$(date +'%Y-%m-%d %_I:%M:%S %p')
  battery=$( \
    echo "100 *" $(cat $batt_prefix/*/{charge_now,charge_full} | paste -s -d "/") \
      | bc -l \
      | cut -d '.' -f 1 \
  )
}

window=$(swaymsg -t get_tree | jq -r '.. | select(.type?) | select(.focused==true) | "\(.app_id // .window_properties.class // "unknown"): \(.name)"')
update_slow
echo "$window | $date |🔋$battery% "

while true; do
  if read -r -t 10 line; then
    window="$line"
  else
    [ $? -le 128 ] && break
    update_slow
  fi
  echo "$window | $date |🔋$battery% "
done < <(
  swaymsg -t subscribe -m '["window", "workspace"]' | \
  jq --unbuffered -r '
    if .change == "focus" or .change == "title" then
      "\(.container.app_id // .container.window_properties.class // "unknown"): \(.container.name)"
    elif .change == "close" then
      ""
    else
      empty
    end'
)
