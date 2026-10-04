#!/bin/sh
# Helper script for reload.ml: the two versions of Reload_lib are
# compiled from reload_lib.ml against one reload_lib.cmi, and kept in
# the directories v1 and v2, with Reload_user.
set -e
case "$1" in
  source)
    sed "s/VERSION/$2/g" reload_lib.ml.in > reload_lib.ml;;
  keep)
    mkdir "v$2"
    mv reload_lib.cmo 'reload_lib$macros.cmo' "v$2"
    cp reload_lib.cmi "v$2";;
  user)
    cp reload_user.cmi reload_user.cmo 'reload_user$macros.cmo' v1
    mv reload_user.cmi reload_user.cmo 'reload_user$macros.cmo' v2
    rm reload_lib.ml;;
esac
