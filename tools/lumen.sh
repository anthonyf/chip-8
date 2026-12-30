#!/bin/sh
# Print the whole path of the directory that lumen is in, having fetched
# it if it is not there. That is where the environment variable LUMEN
# says, if it is set: a checkout of your own, and a relative one is taken
# from the directory above this one. Otherwise it is where ocicl puts it,
# under ocicl/, at the commit that ocicl.csv names. Without ocicl it is
# fetched with git, to the same place.
set -e
cd "$(dirname "$0")/.."
if [ -n "$LUMEN" ]; then
  if [ ! -f "$LUMEN/lumen.asd" ]; then
    echo "No lumen at $LUMEN, where LUMEN says it is." >&2
    exit 1
  fi
  cd "$LUMEN" && pwd
  exit
fi
# The line of ocicl.csv for lumen: its name, git+ADDRESS@COMMIT#ref=COMMIT,
# and the system's file in a directory under ocicl/.
line=$(grep '^lumen, git+' ocicl.csv) || {
  echo "ocicl.csv names no lumen fetched with git." >&2
  exit 1
}
address=$(echo "$line" | sed -n 's|^lumen, git+\([^@#]*\)[@#].*|\1|p')
commit=$(echo "$line" | sed -n 's|.*#ref=\([0-9a-f]*\),.*|\1|p')
name=$(echo "$line" | sed -n 's|.*, \(.*\)/lumen\.asd$|\1|p')
if [ -z "$address" ] || [ -z "$commit" ] || [ -z "$name" ]; then
  echo "Can't read the line of ocicl.csv for lumen: $line" >&2
  exit 1
fi
directory=ocicl/$name
if [ ! -f "$directory/lumen.asd" ]; then
  if command -v ocicl > /dev/null 2>&1; then
    ocicl install >&2
  else
    git init -q "$directory"
    git -C "$directory" fetch -q --depth 1 "$address" "$commit"
    git -C "$directory" checkout -q FETCH_HEAD
  fi
fi
cd "$directory" && pwd
