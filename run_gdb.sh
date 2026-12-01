#!/usr/bin/env bash

set -ueE
#set -x
#echo "S1"



#if [ -v QT_QPA_PLATFORM_PLUGIN_PATH ] ; then
#source ~/.bashrc
#fi

SCRIPT_DIR=$( cd -- "$( dirname -- "${BASH_SOURCE[0]}" )" &> /dev/null && pwd )

cd $SCRIPT_DIR

source configuration.sh #>/dev/null

if [ -v RADIUM_NSM_EXECUTABLE_NAME ] ; then
        export RADIUM_NSM_EXECUTABLE_NAME=$(basename -- "$0")
fi

PWD=`pwd`
export LSAN_OPTIONS=suppressions=$PWD/SanitizerSuppr.txt
export ASAN_OPTIONS="malloc_context_size=200,detect_leaks=0,abort_on_error=1,max_malloc_fill_size=1048576,detect_odr_violation=2,detect_container_overflow=0,detect_stack_use_after_return=0,suppressions=$PWD/SanitizerSupprAddr.txt"

#
# earlier we also had these ASAN_OPTIONS:
#
# allocator_may_return_null=1,  # Don't know why it was added...
# new_delete_type_mismatch=0,   # Because of Qt, but seems to have been fixed now.
# alloc_dealloc_mismatch=0,     # Because of various Vst plugins.

export UBSAN_OPTIONS="print_stacktrace=1:abort_on_error=1"
#suppressions=`pwd`/SanitizerSuppr.txt:
export TSAN_OPTIONS="history_size=7,second_deadlock_stack=1,print_stacktrace=1:abort_on_error=1,suppressions=$PWD/SanitizerSuppr.txt"


THIS_DIR=$(dirname $(readlink -f $0))

if uname -s |grep Linux > /dev/null ; then
    XCB_LIB_DIR=$THIS_DIR/bin/packages/libxcb-1.13/src/.libs
    
    if ! file $XCB_LIB_DIR >/dev/null ; then
		echo "Unable to find directory $XCB_LIB_DIR"
		exit -1
    fi

    export LD_LIBRARY_PATH=$XCB_LIB_DIR${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}
fi

export LD_LIBRARY_PATH="$PWD/bin/packages/python27_install/lib:$PWD/bin/packages/faust/build/lib:$PWD/bin/packages/libpd/libs"${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}

# To avoid buggy qt plugins from crashing radium (very common).
unset QT_QPA_PLATFORMTHEME
unset QT_QPA_PLATFORM
unset QT_PLUGIN_PATH

# Need this one though
export QT_QPA_PLATFORM_PLUGIN_PATH=`$QMAKE -query QT_INSTALL_PLUGINS`

# To avoid freezing X
# (or maybe not. It's extremely annoying when the popup_killscript script ruins a debug session. I've upgraded to fvwm3 now, so maybe it won't happen.)
#
export USE_SAFE_POPUP="1"

export G_DEBUG="fatal-warnings,gc-friendly"

#ulimit -s 655360

#debugger="gdb"
#debugger="lldb --batch -K lldb.batch"
debugger="lldb"
#
#debugger="nnd"
#debugger="lldb -O 'env $FAUST_LD_LIB_PATH'" # LLDB + FAUST/LLVM

dostartnow=false
running_in_emacs=false
autoquit=false

while [[ $# -gt 0 ]]; do
  case $1 in
      -s|--start)
		  dostartnow=true
		  shift
		  ;;
      -aq|--auto-quit)
		  autoquit=true
		  shift
		  ;;
      -i|--in-emacs)
		  running_in_emacs=true;
		  shift
		  ;;
      *)
		  break;
		  ;;
  esac
done


debugger_argline=""
dostartnow_workaround=false

if [ "$debugger" = "gdb" ] ; then
	if $dostartnow ; then
		debugger_argline="-ex run"
	fi
	if $running_in_emacs ; then
		debugger_argline="$debugger_argline -i=im"
	fi
	debugger_argline="$debugger_argline --args"
elif [[ "$debugger" = "lldb"* ]] ; then
	if $dostartnow ; then
		#debugger_argline="-o run"
		# "-o run" prevents Ctrl-C from working. Use workaround instead.
		dostartnow_workaround=true
	fi
	debugger_argline="$debugger_argline --"
fi


unameOut="$(uname -s)"
case "${unameOut}" in
    Linux*)     EXECUTABLE="$RADIUM_TMP_BIN_DIR/radium_linux.bin";;
    Darwin*)    EXECUTABLE="$RADIUM_TMP_BIN_DIR/radium_macos.bin";;
    *)          EXECUTABLE="where_is_radium_for_\"${unameOut}\"?_(change_these_lines_in_run_gdb.sh_to_fix_this)";;
esac

#ldd -r $EXECUTABLE

# The temp script created by the dead code at the bottom of this file is no
# longer made, so this only removes leftovers from old versions. It is kept to
# avoid accumulating such files.
rm -f /tmp/runradiumgdb*.sh

#exec gdb -i=mi $EXECUTABLE
#exec gdb --fullname $EXECUTABLE


exename=/tmp/runradiumgdb$$.sh

# A unique tag for this debug session. lldb/gdb, radium, and the helper
# programs radium starts (radium_progress_window and radium_crashreporter) all
# inherit it. This is what makes it possible to find our own radium and our own
# helper windows without touching radium instances started by someone else (for
# example the developer's normal radium, or a radium started by a test).
export RADIUM_RUN_GDB_SESSION="run_gdb-$$-$(date +%s)"


# Return true if process $1 has this debug session's tag in its environment.
has_session_tag()
{
	if [ -r "/proc/$1/environ" ] ; then
		tr '\0' '\n' < "/proc/$1/environ" 2>/dev/null | grep -qxF "RADIUM_RUN_GDB_SESSION=$RADIUM_RUN_GDB_SESSION"
	else
		# macOS. ps -E only shows the environment of our own processes,
		# which is exactly what we need.
		ps -wwE -p "$1" 2>/dev/null | tr ' ' '\n' | grep -qxF "RADIUM_RUN_GDB_SESSION=$RADIUM_RUN_GDB_SESSION"
	fi
}


# Print the program name of process $1.
process_comm()
{
	if [ -r "/proc/$1/comm" ] ; then
		cat "/proc/$1/comm" 2>/dev/null
	else
		ps -p "$1" -o comm= 2>/dev/null
	fi
}


# Print the pids of all processes whose program name starts with $1 and that
# carry this session's tag. The program name (comm) is truncated to 15
# characters on Linux, so only the first 15 characters are compared.
session_pids()
{
	local want_comm="${1:0:15}"
	local pid
	local comm

	ps -A -o pid=,comm= 2>/dev/null | while read -r pid comm ; do
		comm=${comm##*/}
		if [ "${comm:0:15}" != "$want_comm" ] ; then
			continue
		fi
		if has_session_tag "$pid" ; then
			printf '%s\n' "$pid"
		fi
	done
}


# Print the pid of the radium process belonging to this debug session.
find_radium_pid()
{
	local pid="$(session_pids "$(basename -- "$EXECUTABLE")" | head -n 1)"

	if [ -z "$pid" ] ; then
		return 1
	fi

	printf '%s\n' "$pid"
}


# Print the pid of the debugger that runs this session's radium. Only used to
# avoid sending keys to the shell after the debugger has quit.
find_debugger_pid()
{
	local want="$(basename -- "${debugger%% *}")"
	local pid
	local comm

	for pid in $(pgrep -P $$ 2>/dev/null) ; do
		comm=$(process_comm "$pid") || continue
		if [ "${comm:0:15}" = "${want:0:15}" ] ; then
			printf '%s\n' "$pid"
			return 0
		fi
	done

	return 1
}


# Kill the helper programs that this session's radium started. Only processes
# carrying the session tag are touched. In particular, never use "killall" for
# this: that would also kill the progress window and the crash reporter of every
# other radium instance on the machine, including the developer's normal radium.
cleanup_session_helpers()
{
	local name
	local pid
	local found=0

	for name in radium_progress_window radium_crashreporter ; do
		for pid in $(session_pids "$name") ; do
			kill -TERM "$pid" 2>/dev/null || true
			found=1
		done
	done

	if [ "$found" = "0" ] ; then
		return 0
	fi

	# Give the helpers a moment to close normally before resorting to SIGKILL.
	sleep 0.5

	for name in radium_progress_window radium_crashreporter ; do
		for pid in $(session_pids "$name") ; do
			kill -KILL "$pid" 2>/dev/null || true
		done
	done
}


# xdotool types into whichever window has the keyboard focus. Remember the
# window that has focus now (the terminal this script runs in), so that the
# auto-quitter can never send keys to an unrelated program if the developer
# switches to another window while radium is being debugged.
focus_window=""
focus_pid=""
focus_warning_shown=0


# Return true if process $1 is this script or one of its ancestors.
pid_is_ancestor()
{
	local want="$1"
	local pid=$$
	local i

	for i in $(seq 1 50) ; do
		if [ "$pid" -le 1 ] ; then
			return 1
		fi
		if [ "$pid" = "$want" ] ; then
			return 0
		fi
		pid=$(ps -o ppid= -p "$pid" 2>/dev/null | tr -d ' ')
		if [ -z "$pid" ] ; then
			return 1
		fi
	done

	return 1
}


# Record the window of this script's terminal, but only if it is owned by this
# script or one of its ancestors. A new terminal window may take a moment before
# it gets the focus, so try for a short while. If no such window is found,
# focus_window is left empty, which makes type_keys refuse to send anything.
capture_focus_window()
{
	local i

	for i in $(seq 1 20) ; do
		focus_window=$(xdotool getwindowfocus 2>/dev/null) || focus_window=""
		if [ -n "$focus_window" ] ; then
			focus_pid=$(xdotool getwindowpid "$focus_window" 2>/dev/null) || focus_pid=""
			if [ -n "$focus_pid" ] && pid_is_ancestor "$focus_pid" ; then
				return 0
			fi
		fi
		focus_window=""
		sleep 0.1
	done

	return 1
}


if $autoquit || $dostartnow_workaround ; then
	if command -v xdotool >/dev/null 2>&1 ; then
		capture_focus_window || true
	fi
fi


# Send keys to this script's terminal. Never to any other window.
type_keys()
{
	if [ -z "$focus_window" ] ; then
		if [ "$focus_warning_shown" = "0" ] ; then
			focus_warning_shown=1
			echo "run_gdb.sh: Unable to determine which window belongs to this terminal, so keys are not sent automatically. Type them manually." >&2
		fi
		return 1
	fi

	if [ "$(xdotool getwindowfocus 2>/dev/null)" != "$focus_window" ] ; then
		# Focus is in another window. Move it back to our terminal
		# instead of sending keys to an unrelated program.
		xdotool windowactivate --sync "$focus_window" 2>/dev/null || return 1
	fi

	xdotool type "$1"
}

#export OVERRIDE_RADIUM_QPA=1
#export QT_QPA_PLATFORM="wayland-xcomposite-egl"

autoquitter()
{
	trap '' SIGINT # Prevent Ctrl-C from stopping this process.

	local radium_pid=""
	local i

	# Find the radium process belonging to this debug session. Only processes
	# carrying the session tag are considered, so other radium instances can
	# never be mistaken for ours. Give up if this script exits, so this
	# process never lingers after the debug session.
	until radium_pid=$(find_radium_pid) ; do
		if ! kill -0 "$$" 2>/dev/null ; then
			return 0
		fi
		sleep 0.5
	done

	while kill -0 "$radium_pid" 2>/dev/null ; do
		sleep 0.1
	done

	sleep 0.1
	for i in 1 2 3 ; do
		# Don't send anything once the debugger has quit; the keys
		# would end up in the shell instead.
		find_debugger_pid >/dev/null || break
		type_keys $'q\n'
		sleep 0.1
	done

	#while ps -Af|grep "$EXECUTABLE"|grep "$debugger"  ; do
	#	echo "still alive..."
	#	xdotool type $'q\n'
	#	sleep 5 # Won't sleep too short time. Won't risk xdotool inserting "q\n" to any program having focus.
	#done

	#xdotool type $'q\n'
	#xdotool type $'q\n'
}

if $dostartnow_workaround ; then
	type_keys $'r\n' || true
	echo
fi

#export QT_OPENGL=software
#export QT_XCB_FORCE_SOFTWARE_OPENGL=1
#export LIBGL_ALWAYS_SOFTWARE=1
#export QT_QUICK_BACKEND=software
#export QT_QPA_PLATFORM=offscreen

export VK_LOADER_DEBUG=error,warn,info

# gcc
#G_DEBUG="fatal-warnings,gc-friendly" USE=libedit/readline MANGOHUD_CONFIGFILE=/home/kjetil/radium_qrhi_gfx/MangoHud.conf mangohud LD_PRELOAD=/lib64/libasan.so.8 $debugger $debugger_argline $EXECUTABLE $@

# clang
# Run the debugger in the foreground, so that stdin, Ctrl-C and the terminal
# keep working as usual. The auto-quitter and the helper cleanup find this
# session's processes through RADIUM_RUN_GDB_SESSION instead of the old
# "ps|grep|awk" lookup, which could pick an unrelated radium instance.
if $autoquit ; then
	#eval "autoquitter &>/tmp/log.txt" &
	autoquitter >/dev/null &
fi

ret=0
G_DEBUG="fatal-warnings,gc-friendly" USE=libedit/readline $debugger $debugger_argline $EXECUTABLE "$@" || ret=$?

cleanup_session_helpers

exit $ret

#
# Dead code below. The script has already exited above. This is the old
# temp-script approach, which was used before the debugger was run directly. It
# is kept for reference only, and is not executed.
#
# old stuff below. Don't remember why I needed to do it like this...
#

echo "G_DEBUG="fatal-warnings,gc-friendly" USE=libedit/readline exec $debugger $debugger_argline $EXECUTABLE $@ ; killall -9 radium_progress_window ; killall -9 radium_crashreporter"  > $exename

echo "EXECNAME: $exename"

chmod a+rx $exename

#ldd -r $EXECUTABLE

exec $exename
#bash $exename

# without gdb:
#LD_LIBRARY_PATH=$LD_LIBRARY_PATH G_DEBUG="fatal-warnings,gc-friendly" bin/radium_linux.bin $@; killall -9 radium_progress_window ; killall -9 radium_crashreporter


# to test crashreporter, comment out the above line, and uncomment the next line:
#LD_LIBRARY_PATH=$LD_LIBRARY_PATH G_DEBUG="fatal-warnings,gc-friendly" bin/radium_linux.bin $@

