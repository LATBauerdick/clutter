#!/bin/bash
# Write one Day One entry; runs on the Mac that has Day One, called over ssh by a clutter
# server elsewhere (CLUTTER_DAYONE_SSH, App.dayoneOverSsh). Standard input, in lines:
#   1    the journal (it must exist)
#   2    the cover's URL, or empty
#   3…   the entry's text
# Meant as the forced command of a key that can do nothing else (~/.ssh/authorized_keys):
#   restrict,command="/path/to/clutter/scripts/dayone-entry.sh" ssh-ed25519 AAAA… clutter-dayone
# The entry is written without its cover if the cover cannot be fetched or stored; stderr
# says so. Plain /bin/bash (3.2) and curl, so it needs nothing from the login's PATH.
set -uo pipefail
PATH="/usr/local/bin:/opt/homebrew/bin:/usr/bin:/bin:$PATH"

# "|| true": the last line may come without a newline
IFS= read -r journal || true
IFS= read -r cover || true
text=$(cat)
if [ -z "$journal" ] || [ -z "$text" ]; then
    echo "dayone-entry: need a journal, a cover line and a text on standard input" >&2
    exit 2
fi

# The dayone CLI is sandboxed and reads only its own containers, so the cover goes there.
# Another process may write there only with macOS's leave: over ssh that is Full Disk Access
# for remote logins. -f: an HTTP error page must not end up as the picture.
img="$HOME/Library/Group Containers/5U8NS4GX82.dayoneapp2/__ac.jpg"
attach=()
case "$cover" in
    http://* | https://*)
        if curl -fsSL --proto '=http,https' --retry 5 --retry-max-time 60 -o "$img" -- "$cover"; then
            attach=(-a "$img")
        else
            echo "dayone-entry: no cover (curl exit $?; 23 or 56 = macOS did not let it write the file)" >&2
        fi ;;
    *) echo "dayone-entry: no cover given" >&2 ;;
esac

# ${attach[@]+…}: bash 3.2 calls an empty array unset under set -u
exec dayone -j "$journal" ${attach[@]+"${attach[@]}"} -- new "$text"
