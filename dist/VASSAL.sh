#!/usr/bin/env bash

#
# Execute this file to launch VASSAL on Unix
#

set -e

# --- Work around a locale which cannot read non-ASCII filenames -----
# Java takes its filename encoding from the C locale at start-up. If
# that is ASCII, every non-ASCII path throws InvalidPathException
# (#15314). Only that case is touched, only for the processes started
# here, and it is reported. VASSAL_NO_LOCALE_FIX=1 turns this off.
# This comes before the Java version check, which is itself a JVM launch.
locale_handles_non_ascii() {  # optional arguments: VAR=value ...
  # the locale must load as a whole, and must not be ASCII
  [ -z "$(env "$@" locale 2>&1 >/dev/null)" ] || return 1
  case "$(env "$@" locale charmap 2>/dev/null)" in
    ANSI_X3.4-1968|ANSI_X3.4-1986|US-ASCII|ASCII) return 1 ;;
  esac
  return 0
}

if [ -z "$VASSAL_NO_LOCALE_FIX" ] && command -v locale >/dev/null 2>&1 &&
    ! locale_handles_non_ascii ; then
  locale_fix=
  for loc in C.UTF-8 C.utf8 en_US.UTF-8 en_US.utf8 ; do
    # LC_CTYPE leaves language and formats alone, so prefer it. It is
    # not enough when LC_ALL is set, or when the locale does not load.
    if [ -z "$LC_ALL" ] && locale_handles_non_ascii LC_CTYPE=$loc ; then
      export LC_CTYPE=$loc
      locale_fix="LC_CTYPE=$loc"
      break
    elif locale_handles_non_ascii LC_ALL=$loc ; then
      export LC_ALL=$loc
      locale_fix="LC_ALL=$loc"
      break
    fi
  done
  if [ -n "$locale_fix" ] ; then
    echo "$0: the locale cannot represent non-ASCII filenames; running VASSAL with $locale_fix. Set VASSAL_NO_LOCALE_FIX=1 to prevent this." >&2
  else
    echo "$0: the locale cannot represent non-ASCII filenames, and no UTF-8 locale is installed to use instead." >&2
  fi
fi

# Get java from PATH if not set in environment
JAVA="${JAVA:-$(which java 2>/dev/null || : )}"

# Check that java exists
if [ ! -x "$JAVA" ]; then
  echo "Error: $JAVA cannot be run. Please ensure that Java is installed." 2>&1
  exit 1
fi

# Dereference any possible symbolic link to executable script, then find
# absolute path where VASSAL is installed 
EXEC_PATH=$(realpath "$0")
INSTALL_DIR=$(dirname "${EXEC_PATH}")

# Check that java is new enough
if ! "$JAVA" -classpath "$INSTALL_DIR"/lib/Vengine.jar VASSAL.launch.JavaVersionChecker 2>/dev/null ; then
  echo "Error: $JAVA is too old to run this version of Vassal. Please use Java 17 or later." 2>&1
  exit 1
fi

# Launch VASSSAL
"$JAVA" -Duser.dir="$INSTALL_DIR" -classpath "$INSTALL_DIR"/lib/Vengine.jar VASSAL.launch.ModuleManager "$@"
