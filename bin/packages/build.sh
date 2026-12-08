#!/usr/bin/env bash

set -eEu
#set -x

# Version of the vendored Tcl/Tk sources in this directory. The Linux wish
# (build_tcltk_wish_linux.sh) and the macOS Wish.app (build_tcltk_wish_darwin)
# are both built from the same tarballs, so both platforms run the same Tcl/Tk.
# Sources: tcl$RADIUM_TCLTK_VERSION-src.tar.gz and
#          tk$RADIUM_TCLTK_VERSION-aa-src.tar.gz
export RADIUM_TCLTK_VERSION=9.1.1

setup_build_environment() {

	export PYTHONEXE_NOT_AVAILABLE_YET=1

	# Might want to uncomment the line below to make faust build with support for llvm.
	#export RADIUM_USE_CLANG=1

	#export INCLUDE_FAUSTDEV_BUT_NOT_LLVM=1 # Don't push!

	pushd ../../
	source configuration.sh
	popd

	unset CFLAGS
	unset CFLAGS
	unset CPPFLAGS
	unset LDFLAGS
	unset CXXFLAGS

	RELEASE_BUILD=true
	#RELEASE_BUILD=false

	if $RELEASE_BUILD ; then
		export COMMON_CFLAGS="-mtune=generic -fPIC -fno-strict-aliasing -Wno-misleading-indentation "
	else
		export COMMON_CFLAGS="-ggdb3 -fno-omit-frame-pointer -fPIC -fno-strict-aliasing -Wno-misleading-indentation "
	fi

	if uname -s |grep Darwin ; then
		if [[ -z "${MACOSX_DEPLOYMENT_TARGET}" ]]; then
			echo "MACOSX_DEPLOYMENT_TARGET not set"
			exit -1
		fi
		export COMMON_CFLAGS="$COMMON_CFLAGS -mmacosx-version-min=${MACOSX_DEPLOYMENT_TARGET}"
		# Universal binaries. (Used for faust, fluidsynth, qscintilla, etc.)
		export DARWIN_ARCH_FLAGS="-arch arm64 -arch x86_64 "
		export DARWIN_MIN_FLAGS="-mmacosx-version-min=${MACOSX_DEPLOYMENT_TARGET}"
		export DARWIN_CMAKEOPT="-DCMAKE_OSX_ARCHITECTURES=\"arm64;x86_64\" -DCMAKE_OSX_DEPLOYMENT_TARGET=${MACOSX_DEPLOYMENT_TARGET}"
	else
		export DARWIN_ARCH_FLAGS=""
		export DARWIN_MIN_FLAGS=""
		export DARWIN_CMAKEOPT=""
	fi
	
	if ! arch |grep -e arm -e aarch64 ; then
		export COMMON_CFLAGS="$COMMON_CFLAGS -msse2 -mfpmath=sse "
	fi

	if [[ $RADIUM_USE_CLANG == 0 ]] ; then
		export COMMON_CFLAGS="$COMMON_CFLAGS -fmax-errors=5 "
	fi

	set_var QT_CPPFLAGS ""
	set_var QT_LDFLAGS ""

	export CFLAGS="$COMMON_CFLAGS "
	export CPPFLAGS="$QT_CPPFLAGS $COMMON_CFLAGS "
	export CXXFLAGS="$QT_CPPFLAGS $COMMON_CFLAGS "
	export LDFLAGS="$QT_LDFLAGS"

	DASCC=gcc
	DASCXX=g++


	if ! is_0 $RADIUM_USE_CLANG ; then
		DASCC=clang
		DASCXX=clang++
	fi




	#rm -f /tmp/radium
	#ln -s `pwd` /tmp/radium
	PWD=`pwd`
	PREFIX=`dirname $PWD/$0`
	#echo $PREFIX
	#exit

}

#http://www.python.org
#tar xvzf Python-2.2.2.tgz
#cd Python-2.2.2
#./configure --prefix=/tmp/radium --with-threads
#make
#make install
#cd ..



#tar xvf setxkbmap_56346c72127303a445a273217f7633c2afb29cfc.tar
#cd setxkbmap
#make clean
#./configure --prefix=/usr
#make
#cd ..


build_faust() {

	rm -fr faust
	tar xvzf faust-2.88.0.tar.gz
	mv faust-2.88.0 faust
	cd faust
	
	#patch -p0 < ../faust_polydsp_fadeout.patch
	#patch -p0 < ../faust_soundfiles_clickfix.patch
	patch -p0 < ../faust_soundfile_padding.patch
	patch -p0 < ../faust_fopenat_nochdir.patch
	patch -p0 < ../faust_fix_hang.patch
	patch -p0 < ../faust_fix_eval_recursion.patch
	patch -p0 < ../faust_fix_apply_memo.patch
	patch -p0 < ../faust_fix_svg_folding.patch
	patch -p0 < ../faust_fix_fft_route.patch
	patch -p0 < ../faust_fix_formant_eval.patch
	
	### this line is needed to build on artix
	#export LIBNCURSES_PATH=$(shell find /usr -name libncursesw_g.a)
    
	cp ../faust_targets.cmake build/targets/most.cmake
    
	if is_0 $FAUST_USES_LLVM ; then
		cp ../faust_radium_nonllvm.cmake build/backends/most.cmake
	else
		cp ../faust_radium_llvm.cmake build/backends/most.cmake
		export ORGTEMPPATH=$PATH
		export PATH=$($LLVM_CONFIG_BIN --bindir):$PATH
		#echo "PATH: $PATH"
	fi
	
	# LLVM's static component libraries include libLLVMLineEditor.a, which uses
	# libedit. Some distributions build LLVM with editline support but forget to
	# report -ledit in "llvm-config --system-libs" (e.g. the llvm21 RPMs on
	# AlmaLinux/RHEL). Without it, linking the faust binary fails with undefined
	# references to el_set()/history, and libfaust.so is created with unresolved
	# el_*/history symbols, so Radium cannot load it either. Add -ledit ourselves
	# when llvm-config doesn't provide it and libedit can be linked.
	FAUST_LLVM_LDFLAGS=""
	if ! is_0 $FAUST_USES_LLVM ; then
		if ! ${LLVM_CONFIG_BIN} --system-libs 2> /dev/null | grep -q -- "-ledit" ; then
			if printf 'int main(void) { return 0; }\n' | $DASCC -x c - -ledit -o /dev/null > /dev/null 2>&1 ; then
				echo "Note: llvm-config does not report -ledit, but libedit is available. Adding it to the faust link."
				FAUST_LLVM_LDFLAGS="-DCMAKE_CXX_STANDARD_LIBRARIES=-ledit"
			fi
		fi

		# libfaust.so embeds a *static* LLVM, and LLVM marks its public symbols
		# with default visibility. A plain link therefore exports all of them
		# (~39k symbols, including globals such as llvm::KnownAssumptionStrings
		# and class destructors such as llvm::TensorSpec::~TensorSpec()) from
		# libfaust.so, and they interpose with any other LLVM in the host
		# process. Hosts do load another LLVM: Mesa's llvmpipe/lavapipe drivers
		# link the system libLLVM.so, so any program that opens a GL or Vulkan
		# context while libfaust is loaded ends up with two LLVM copies in one
		# process. Symbols then resolve to whichever copy came first, so e.g. an
		# object constructed by one copy is destroyed through the other copy's
		# destructor: double frees and heap corruption, observed as a crash in
		# libfaust's static destructors at exit (in llvm::KnownAssumptionStrings'
		# StringMap, or llvm::TensorSpec's destructor).
		#
		# --exclude-libs,ALL makes the symbols that come from the static LLVM
		# archives local to libfaust.so, so its LLVM stays private. libfaust's
		# own API is compiled from object files (not archives) and stays
		# exported. macOS dylibs use two-level namespaces and cannot interpose
		# this way, and the flag is ELF-only.
		if [ "$(uname -s)" = "Linux" ] ; then
			FAUST_LLVM_LDFLAGS="$FAUST_LLVM_LDFLAGS -DCMAKE_SHARED_LINKER_FLAGS=-Wl,--exclude-libs,ALL"
		fi
	fi

	# Use all CPUs when building faust.
	JOBS=$(nproc)
	
	#sed -i.backup "s/(BUILDLOCATION)$/(BUILDLOCATION) -j${JOBS}/" Makefile
	#exit -1

	echo "\n\nNote: Faust might fail if built with gcc. To work around that, simply build faust with clang instead, temporarily setting RADIUM_USE_CLANG=1 only when building faust.\n\n"
	
	# release build
	BUILDOPT="--config Release -j${JOBS}" VERBOSE=1 CFLAGS="$CFLAGS" CXXFLAGS="$CXXFLAGS" CMAKEOPT="-DCMAKE_BUILD_TYPE=Release -DSELF_CONTAINED_LIBRARY=on -DCMAKE_CXX_COMPILER=`which $DASCXX` -DCMAKE_C_COMPILER=`which $DASCC` $DARWIN_CMAKEOPT $FAUST_LLVM_LDFLAGS" make most
	
	if ! is_0 $FAUST_USES_LLVM ; then
		export PATH=$ORGTEMPPATH
		unset ORGTEMPPATH
	fi
    
    
	# debug build
	#VERBOSE=1 CFLAGS="$CFLAGS" CXXFLAGS="$CXXFLAGS" CMAKEOPT="-DCMAKE_BUILD_TYPE=Debug -DSELF_CONTAINED_LIBRARY=on -DCMAKE_CXX_COMPILER=`which $DASCXX` -DCMAKE_C_COMPILER=`which $DASCC` " make most
    
	cd ..
}

build_libpds() {

    NOWARNS="-Wno-return-mismatch -Wno-implicit-function-declaration -Wno-int-conversion -Wno-implicit-int -Wno-strict-prototypes -Wno-incompatible-pointer-types -std=gnu17"
    
    rm -fr libpd-master
    tar xvzf libpd-master.tar.gz
    cd libpd-master/
    sed -i.backup "/define CFLAGS/ s|\")| -I/usr/include/tirpc $NOWARNS\")|" make.scm
    sed -i.backup 's/k_cext$//' make.scm
    sed -i.backup 's/oscx //' make.scm
    sed -i.backup "s/gcc -O3/gcc -fcommon -O3 $NOWARNS/" make.scm

    GLIBCVERSION=`ldd --version | head -n 1 | awk '{print $NF}'`
    if [[ $GLIBCVERSION > 2.34 ]] ; then
		sed -i.backup 's/#define fsqrt sqrt/#include <math.h>\nstatic float fsqrt(float val){return sqrt(val);}/g' pure-data/extra/fiddle~/fiddle~.c
		sed -i.backup 's/fsqrt/myfsqrt/g' pure-data/extra/fiddle~/fiddle~.c
    fi
    
    make clean
    CPPFLAGS="$CFLAGS $NOWARNS" make -j`nproc`
    cd ..
}


# Official libpd (https://github.com/libpd/libpd), tracking current Pd Vanilla.
# Built with multiple instance support (PDINSTANCE/PDTHREADS).
build_libpd() {

    rm -fr libpd
    tar xvzf libpd-0.16.1.tar.gz
    cd libpd/

    # Apply Radium's patches.
    for patch_file in ../libpd_patches/*.patch ; do
        patch -p1 --batch --forward < "$patch_file"
    done

    # Always build with debug symbols and frame pointers. The Makefile's
    # OPT_CFLAGS contains -fomit-frame-pointer, but ADDITIONAL_CFLAGS is
    # appended last, so -fno-omit-frame-pointer overrides it.
    LIBPD_DEBUG_FLAGS="-g -fno-omit-frame-pointer ${LIBPD_EXTRA_CFLAGS:-}"

    LIBPD_LINK_FLAGS=""

    if uname -s |grep Darwin ; then
        # Build universal, same as the other Mac packages. (Debug builds of
        # Radium are arm64 only, while release builds are arm64+x86_64.)
        LIBPD_DEBUG_FLAGS="$LIBPD_DEBUG_FLAGS $DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS"
        LIBPD_LINK_FLAGS="$DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS"

        # The dylib is placed in the bundled packages directory, both for dev
        # builds (via the /tmp/radium_bin/packages symlink) and for Radium.app.
        LIBPD_LINK_FLAGS="$LIBPD_LINK_FLAGS -Wl,-install_name,@executable_path/packages/libpd/libs/libpd.dylib"

        # The Mac GUI only runs the self-contained Tcl/Tk 9.1 Wish.app built by
        # build_tcltk_wish_darwin (see libpd patch 16-macos-wish-app.patch).
        # Never fall back to a wish installed on the machine: the system
        # /usr/bin/wish is Tk 8.5, which is killed by newer versions of MacOS.
    else
        LIBPD_TARGET=$(${CC:-cc} -dumpmachine 2>/dev/null || true)
        case "$LIBPD_TARGET" in
            *mingw*|*cygwin*|*msys*)
                # The link flags for the target are set by the Makefile.
                LIBPD_LINK_FLAGS=""
                ;;
            *)
                LIBPD_LINK_FLAGS="-Wl,-soname,libpd.so"
                ;;
        esac
    fi

    make clean
    make -j`nproc` libpd STATIC=true MULTI=true UTIL=true EXTRA=true ADDITIONAL_CFLAGS="$LIBPD_DEBUG_FLAGS" ADDITIONAL_LDFLAGS="$LIBPD_LINK_FLAGS"

    # Note: Radium's libpds wrapper (libpds/) for pd2 (not pd1) is compiled directly into the
    # Radium binary by Makefile.Qt, so there's nothing to build here.

    cd ..
}


# Build the self-contained Wish.app that the Pd2 instrument uses to show the
# Pd GUI (tcl/pd-gui.tcl). It is installed as libpd/Wish.app, next to the
# pure-data directory, and is the only wish the Pd2 GUI is allowed to run
# (see libpd patch 16-macos-wish-app.patch).
#
# wish is just the Tk shell, so this bundles both Tcl (interpreter + script
# library) and Tk (widgets + script library) as frameworks inside the app,
# built from the pinned tarballs. The "embedded" make targets are the ones
# pure-data uses (see pure-data/mac/tcltk-wish.sh).
#
# The same Tcl/Tk version (RADIUM_TCLTK_VERSION, see the top of this file) is
# used by the Linux wish, and the Tk tarball is the antialiased Radium fork;
# its Cairo/GDI+ canvas code is not compiled on macOS, so Aqua builds the
# stock Tk rendering.
#
# The build is universal (x86_64+arm64) with the same macOS deployment target
# as the rest of Radium, since create_app.sh checks every Mach-O file in the
# app bundle.
build_tcltk_wish_darwin() {

    # Same Tcl/Tk version as the Linux wish. Note: the framework dir is
    # "Versions/9.1" for all 9.1.x releases, hence the major.minor version.
    TCLTK_VERSION="${RADIUM_TCLTK_VERSION:-9.1.1}"
    TCLTK_FRAMEWORK_VERSION="${TCLTK_VERSION%.*}"
    TCL_TARBALL="`pwd`/tcl$TCLTK_VERSION-src.tar.gz"
    TK_TARBALL="`pwd`/tk$TCLTK_VERSION-aa-src.tar.gz"
    WISH_DIR="`pwd`/tcltk-wish-embedded"
    WISH_APP="`pwd`/libpd/Wish.app"

    if [ ! -e libpd/pure-data/tcl/pd-gui.tcl ]; then
        echo "build_tcltk_wish: libpd has not been extracted yet (missing libpd/pure-data/tcl/pd-gui.tcl). Run build_libpd first." >&2
        exit 1
    fi

    rm -rf tcl$TCLTK_VERSION tk$TCLTK_VERSION "$WISH_DIR" build

    tar xvzf "$TCL_TARBALL"
    tar xvzf "$TK_TARBALL"

    CFLAGS="$DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS" make -C tcl$TCLTK_VERSION/macosx embedded
    CFLAGS="$DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS" make -C tk$TCLTK_VERSION/macosx embedded
    CFLAGS="$DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS" make -C tcl$TCLTK_VERSION/macosx install-embedded INSTALL_ROOT="$WISH_DIR"
    CFLAGS="$DARWIN_ARCH_FLAGS $DARWIN_MIN_FLAGS" make -C tk$TCLTK_VERSION/macosx install-embedded INSTALL_ROOT="$WISH_DIR"

    rm -rf "$WISH_APP"
    cp -a "$WISH_DIR/Applications/Utilities/Wish.app" "$WISH_APP"

    # Fail here instead of producing a bundle whose frameworks Tcl/Tk cannot
    # load, e.g. after a version bump that forgets to update the framework
    # version above.
    for framework in Tcl Tk ; do
        if [ ! -d "$WISH_APP/Contents/Frameworks/$framework.framework/Versions/$TCLTK_FRAMEWORK_VERSION" ]; then
            echo "build_tcltk_wish: $framework.framework/Versions/$TCLTK_FRAMEWORK_VERSION is missing from $WISH_APP" >&2
            exit 1
        fi
    done

    # Tk's install-embedded is supposed to point the Wish binary to the
    # frameworks inside the app, but its install_name_tool invocation fails
    # with current Xcode versions, leaving references to /Library/Frameworks
    # (where Tcl/Tk normally is not installed) in place. Fix the install
    # names here instead.
    chmod -R u+w "$WISH_APP"
    TCL_FRAMEWORK=/Library/Frameworks/Tcl.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tcl
    TK_FRAMEWORK=/Library/Frameworks/Tk.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tk
    install_name_tool -change $TCL_FRAMEWORK @executable_path/../Frameworks/Tcl.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tcl "$WISH_APP/Contents/MacOS/Wish"
    install_name_tool -change $TK_FRAMEWORK @executable_path/../Frameworks/Tk.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tk "$WISH_APP/Contents/MacOS/Wish"
    install_name_tool -id @executable_path/../Frameworks/Tcl.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tcl "$WISH_APP/Contents/Frameworks/Tcl.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tcl"
    install_name_tool -id @executable_path/../Frameworks/Tk.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tk "$WISH_APP/Contents/Frameworks/Tk.framework/Versions/$TCLTK_FRAMEWORK_VERSION/Tk"

    rm -rf tcl$TCLTK_VERSION tk$TCLTK_VERSION "$WISH_DIR" build
}


# Build/install the self-contained antialiased Tcl/Tk wish that the Pd2
# instrument uses to show the Pd GUI on Linux. It is installed as
# libpd/pure-data/bin/wish, where libpd patch 20-linux-bundled-wish.patch makes
# sys_startgui() look for it.
#
# install_tcltk_aa_linux.sh installs a prebuilt wish from ~/tlc_tk_antialiased
# when one is available (a development shortcut). Otherwise the sources
# vendored in this directory are built by build_tcltk_wish_linux.sh, so a
# fresh clone works without any local Tcl/Tk build.
build_tcltk_wish_linux() {

    TCLTK_DEST="`pwd`/libpd/pure-data"

    if [ ! -e "$TCLTK_DEST/tcl/pd-gui.tcl" ]; then
        echo "build_tcltk_wish_linux: libpd has not been extracted yet (missing $TCLTK_DEST/tcl/pd-gui.tcl). Run build_libpd first." >&2
        exit 1
    fi

    if ! "`pwd`/install_tcltk_aa_linux.sh" --dest "$TCLTK_DEST" ; then
        "`pwd`/build_tcltk_wish_linux.sh" --dest "$TCLTK_DEST"
    fi
}


# Build the dynamically loaded Pd externals used by the Pd2 instrument.
# The library list, pinned sources and per-library build options live in
# pd_externals/pd_externals.list. The externals are compiled against the
# libpd headers with the same multi-instance settings as libpd itself
# (-DPDINSTANCE -DPDTHREADS), since pd_this is a TLS symbol and the
# s_float/s_list globals are per-instance macros that are not exported by
# the MULTI build of libpd.
#
# Each library is installed into its own subdirectory of bin/pd/externals;
# the Pd2 instrument adds every subdirectory to its search path.
#
# The author/copyright/license keys in the manifest are written to
# pd/externals/pd2-externals-credits.txt, which the Help menu's "List of
# included Pd externals in Pd2" listing (bin/scheme/main_menus.scm) reads.
build_pd_externals() {

    EXTERNALS_SRC="`pwd`/pd_externals"
    BUILD_EXTERNAL="`pwd`/build_pd_external.sh"
    EXTERNALS_DIR="${PD2_EXTERNALS_DIR:-`pwd`/../pd/externals}"

    if [ ! -f "$BUILD_EXTERNAL" ]; then
        echo "Missing $BUILD_EXTERNAL" >&2
        exit 1
    fi
    if [ ! -f "$EXTERNALS_SRC/pd_externals.list" ]; then
        echo "Missing $EXTERNALS_SRC/pd_externals.list" >&2
        exit 1
    fi

    rm -rf "$EXTERNALS_DIR"
    mkdir -p "$EXTERNALS_DIR"

    name=""
    tarball=""
    srcdir=""
    flags=""
    args=""
    args_darwin=""
    args_linux=""
    args_windows=""
    patches=""
    exclude=""
    install_dirs=""
    headers=""
    platforms=""
    cppflags=""
    cflags=""
    author=""
    copyright=""
    license=""
    submodule_path=""
    submodule_tarball=""
    pd_externals_credits=""

    build_one() {
        [ -n "$name" ] || return 0

        # For development: build only the named libraries.
        if [ -n "${PD2_EXTERNALS_ONLY:-}" ]; then
            case " $PD2_EXTERNALS_ONLY " in
                *" $name "*) ;;
                *) return 0 ;;
            esac
        fi

        # Skip libraries that are known not to build for this target.
        if [ -n "${PD2_EXTERNALS_SKIP:-}" ]; then
            case " $PD2_EXTERNALS_SKIP " in
                *" $name "*) return 0 ;;
            esac
        fi

        # Skip libraries that are only built for some platforms. The target is
        # 'Linux', 'Darwin' or 'Windows'; compare case-insensitively.
        if [ -n "$platforms" ]; then
            target_os="`echo "${PD2_TARGET_OS:-$(uname -s)}" | tr '[:upper:]' '[:lower:]'`"
            case " `echo $platforms | tr '[:upper:]' '[:lower:]'` " in
                *" $target_os "*) ;;
                *)
                    echo
                    echo "==== Skipping Pd external '$name' (not built for $target_os) ===="
                    return 0
                    ;;
            esac
        fi

        # Extra arguments that only apply to one platform.
        case "${PD2_TARGET_OS:-$(uname -s)}" in
            Darwin)  args="$args $args_darwin" ;;
            Linux)   args="$args $args_linux" ;;
            Windows) args="$args $args_windows" ;;
        esac

        echo
        echo "==== Building Pd external '$name' ===="

        tarball_path="$EXTERNALS_SRC/$tarball"
        if [ ! -f "$tarball_path" ]; then
            echo "Tarball not found: $tarball_path" >&2
            exit 1
        fi

        rm -rf "`pwd`/$srcdir"
        tar xzf "$tarball_path"

        # Directories/files not wanted in the build can be listed in exclude.
        if [ -n "$exclude" ]; then
            for exclude_path in $exclude ; do
                rm -rf "`pwd`/$srcdir/$exclude_path"
            done
        fi

        # Some projects use git submodules whose contents GitHub's archive
        # does not contain. submodule_tarball is a separately pinned archive
        # that is copied over submodule_path after extraction.
        if [ -n "$submodule_path" ]; then
            sub_tarball_path="$EXTERNALS_SRC/$submodule_tarball"
            if [ ! -f "$sub_tarball_path" ]; then
                echo "Submodule tarball not found: $sub_tarball_path" >&2
                exit 1
            fi

            sub_tmpdir="`pwd`/.pd2-submodule-$$"
            rm -rf "$sub_tmpdir"
            mkdir -p "$sub_tmpdir"
            tar xzf "$sub_tarball_path" -C "$sub_tmpdir"
            sub_source="`find "$sub_tmpdir" -mindepth 1 -maxdepth 1 -type d | head -n 1`"
            if [ -z "$sub_source" ]; then
                echo "Could not find the top-level directory in $submodule_tarball" >&2
                rm -rf "$sub_tmpdir"
                exit 1
            fi
            rm -rf "`pwd`/$srcdir/$submodule_path"
            mkdir -p "`pwd`/$srcdir/$submodule_path"
            cp -a "$sub_source"/. "`pwd`/$srcdir/$submodule_path/"
            rm -rf "$sub_tmpdir"
        fi

        for patch_file in $patches ; do
            patch -p1 -d "$srcdir" --batch --forward < "$EXTERNALS_SRC/$patch_file"
        done

        # Word splitting of $flags, $args, $cppflags and $cflags is intentional.
        BUILD_ENV=()
        if [ -n "$cppflags" ]; then
            BUILD_ENV+=("PD2_CPPFLAGS=$cppflags")
        fi
        if [ -n "$cflags" ]; then
            BUILD_ENV+=("PD2_CFLAGS=$cflags")
        fi

        # shellcheck disable=SC2086
        env ${BUILD_ENV[@]+"${BUILD_ENV[@]}"} \
            "$BUILD_EXTERNAL" $flags --dest "$EXTERNALS_DIR" --lib-name "$name" \
            "`pwd`/$srcdir" $args

        # Extra subdirectories (e.g. examples) shipped next to the library.
        if [ -n "$install_dirs" ]; then
            for extra_dir in $install_dirs ; do
                if [ -d "`pwd`/$srcdir/$extra_dir" ]; then
                    cp -a "`pwd`/$srcdir/$extra_dir" "$EXTERNALS_DIR/$name/"
                else
                    echo "install_dirs entry not found: $srcdir/$extra_dir" >&2
                    exit 1
                fi
            done
        fi

        # Files shipped next to the library. Names not found in the source
        # tree are taken from the libpd headers (e.g. m_pd.h), so externals
        # that compile code at runtime can ship the exact Pd headers they
        # were built against.
        if [ -n "$headers" ]; then
            LIBPD_HEADERS="${PD2_LIBPD_SRC:-`pwd`/libpd/pure-data/src}"
            for header in $headers ; do
                if [ -f "`pwd`/$srcdir/$header" ]; then
                    cp -p "`pwd`/$srcdir/$header" "$EXTERNALS_DIR/$name/"
                elif [ -f "$LIBPD_HEADERS/$header" ]; then
                    cp -p "$LIBPD_HEADERS/$header" "$EXTERNALS_DIR/$name/"
                else
                    echo "headers entry not found: $header (in $srcdir or $LIBPD_HEADERS)" >&2
                    exit 1
                fi
            done
        fi

        # Credits for the "List of included Pd externals in Pd2" listing.
        pd_externals_credits+="$name|$author|$copyright|$license
"
    }

    while IFS= read -r line || [ -n "$line" ] ; do
        line="${line%$'\r'}"
        case "$line" in
            ""|\#*)
                continue
                ;;
        esac
        case "$line" in
            \[*\])
                build_one
                name="${line#[}"
                name="${name%]}"
                tarball=""
                srcdir=""
                flags=""
                args=""
                args_darwin=""
                args_linux=""
                args_windows=""
                patches=""
                exclude=""
                install_dirs=""
                headers=""
                platforms=""
                cppflags=""
                cflags=""
                author=""
                copyright=""
                license=""
                submodule_path=""
                submodule_tarball=""
                ;;
            *=*)
                key="${line%%=*}"
                value="${line#*=}"
                key="`echo "$key" | tr -d '[:space:]'`"
                value="`echo "$value" | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//'`"
                case "$key" in
                    tarball)          tarball="$value" ;;
                    srcdir)           srcdir="$value" ;;
                    flags)            flags="$value" ;;
                    args)             args="$value" ;;
                    args_darwin)      args_darwin="$value" ;;
                    args_linux)       args_linux="$value" ;;
                    args_windows)     args_windows="$value" ;;
                    patches)          patches="$value" ;;
                    exclude)          exclude="$value" ;;
                    install_dirs)     install_dirs="$value" ;;
                    headers)          headers="$value" ;;
                    platforms)        platforms="$value" ;;
                    cppflags)         cppflags="$value" ;;
                    cflags)           cflags="$value" ;;
                    author)           author="$value" ;;
                    copyright)        copyright="$value" ;;
                    license)          license="$value" ;;
                    submodule_path)   submodule_path="$value" ;;
                    submodule_tarball) submodule_tarball="$value" ;;
                esac
                ;;
        esac
    done < "$EXTERNALS_SRC/pd_externals.list"
    build_one

    printf '%s' "$pd_externals_credits" > "$EXTERNALS_DIR/pd2-externals-credits.txt"

    # Check the dynamic symbol tables of libpd and all installed externals for
    # clashes. The externals are loaded with dlopen(RTLD_GLOBAL), so an
    # external data symbol that libpd also defines (ggee's slider_widgetbehavior
    # used to shadow the built-in [hsl]/[vsl] behavior) and ambiguous undefined
    # references (load-order dependent) are real bugs. See
    # pd_externals/check_symbol_clashes.sh.
    if [ -z "${PD2_SKIP_SYMBOL_CLASH_CHECK:-}" ]; then
        "$EXTERNALS_SRC/check_symbol_clashes.sh" --externals "$EXTERNALS_DIR"
    fi
}


build_qhttpserver() {

    rm -fr qhttpserver-master
    tar xvzf qhttpserver-master.tar.gz
    cd qhttpserver-master/
    echo "CONFIG += staticlib" >> src/src.pro
	patch -p1 <../qhttpserver_qt6.patch
    $QMAKE
    make -j`nproc` # necessary to create the moc files.
    cd ..
}


#rm -fr sndlib
#tar xvzf sndlib.tar.gz
#cd sndlib
#patch -p0 <../sndlib.patch
#cd ..


#http://www.hpl.hp.com/personal/Hans_Boehm/gc/
build_gc() {
    GC_VERSION=8.2.12
	#GC_VERSION=7.6.26
    LIBATOMIC_VERSION=7.8.0
    rm -fr gc-$GC_VERSION libatomic_ops-$LIBATOMIC_VERSION
    tar xvzf gc-$GC_VERSION.tar.gz
    #mv bdwgc-$GC_VERSION gc-$GC_VERSION
    tar xvzf libatomic_ops-$LIBATOMIC_VERSION.tar.gz
    cd gc-$GC_VERSION
    ln -s ../libatomic_ops-$LIBATOMIC_VERSION libatomic_ops
    #echo 'void RADIUM_ensure_bin_packages_gc_is_used(void){ABORT("GC not configured properly");}' >>malloc.c
    echo 'void RADIUM_ensure_bin_packages_gc_is_used(void){}' >>malloc.c
    echo '#if defined(GC_ASSERTIONS) || !defined(NO_DEBUGGING)' >>malloc.c
    echo "#error "nope"" >>malloc.c
    echo "#endif" >>malloc.c
    #patch -p1 <../gcdiff.patch
    #./autogen.sh
    CFLAGS="-mtune=generic -g -O2" ./configure --enable-static --disable-shared --disable-gc-debug --disable-gc-assertions
    CFLAGS="-mtune=generic -g -O2" make -j`nproc`
    cd ..
}

build_fluidsynth() {

    rm -fr fluidsynth-1.1.6
    tar xvzf fluidsynth-1.1.6.tar.gz
    cd fluidsynth-1.1.6
    make clean
    # Note: Old autoconf preprocessor sanity checks fail when CFLAGS/CPPFLAGS contain
    # multiple -arch flags ("cannot use 'cpp-output' output with multiple -arch options"),
    # so configure is run without arch flags, and arch flags are passed to make instead.
    CFLAGS="-fPIC -fno-strict-aliasing -O3 -DDEFAULT_SOUNDFONT=\\\"\\\"" CPPFLAGS="-fPIC -fno-strict-aliasing -O3" CXXFLAGS="-fPIC -fno-strict-aliasing -O3" LDFLAGS="" CC=$DASCC CXX=$DASCXX ./configure --enable-static --disable-aufile-support --disable-pulse-support --disable-alsa-support --disable-libsndfile-support --disable-portaudio-support --disable-oss-support --disable-midishare --disable-jack-support --disable-coreaudio --disable-coremidi --disable-dart --disable-lash --disable-ladcca --disable-aufile-support --disable-dbus-support --without-readline
    # --enable-debug
    make -j`nproc` CFLAGS="-fPIC -fno-strict-aliasing -O3 -DDEFAULT_SOUNDFONT=\\\"\\\" $DARWIN_MIN_FLAGS $DARWIN_ARCH_FLAGS" CPPFLAGS="-fPIC -fno-strict-aliasing -O3 $DARWIN_MIN_FLAGS $DARWIN_ARCH_FLAGS" CXXFLAGS="-fPIC -fno-strict-aliasing -O3 $DARWIN_MIN_FLAGS $DARWIN_ARCH_FLAGS" LDFLAGS="$DARWIN_MIN_FLAGS $DARWIN_ARCH_FLAGS"
    cd ..
}

build_libgig ()
{
	exit -1 # this stuff is done in the makefile now. The lines below are only kept for reference.
	rm -fr libgig
	tar xvjf libgig-4.2.0.tar.bz2
	mv libgig-4.2.0 libgig
	cd libgig
	patch -p1 <../libgig_dont_check_loops.patch
	patch -p1 <../libgig_win32.patch
	make clean
	CFLAGS="-O3 -fno-strict-aliasing" CPPFLAGS="-O3 -fno-strict-aliasing" CXXFLAGS="-O3 -fno-strict-aliasing" CC=$DASCC CXX=$DASCXX ./configure
	CFLAGS="$CFLAGS" CPPFLAGS="$CPPFLAGS" CPPFLAGS="$CXXFLAGS" make -j8
	cd ..
}


build_qscintilla() {
    # QScintilla
    rm -fr QScintilla_gpl-2.10.8 QScintilla_src-2.14.0
    tar xvzf QScintilla_src-2.14.0.tar.gz 
    cd QScintilla_src-2.14.0/src
    echo "CONFIG += staticlib" >> qscintilla.pro
    if uname -s |grep Darwin ; then
		$QMAKE QMAKE_CFLAGS+="$DARWIN_ARCH_FLAGS" QMAKE_CXXFLAGS+="$DARWIN_ARCH_FLAGS" QMAKE_LFLAGS+="$DARWIN_ARCH_FLAGS"
		# install_name_tool can't handle fat archive members. Not needed for a static lib anyway.
		sed -i '' '/install_name_tool -id/d' Makefile
    else
		$QMAKE
    fi
    patch -p0 <../../qscintilla.patch
    make -j`nproc`
    cd ../..
}


#if [[ $RADIUM_QT_VERSION == 5 ]]
#then
#    rm -fr qtstyleplugins-src-5.0.0/
#    tar xvzf qtstyleplugins-src-5.0.0.tar.gz
#    cd qtstyleplugins-src-5.0.0/
#    `../../../find_moc_and_uic_paths.sh qmake`
#    CFLAGS="$CFLAGS" CPPFLAGS="$CPPFLAGS" CPPFLAGS="$CXXFLAGS" make -j`nproc`
#    cd ../
#fi

build_xcb() {
    
    if ! is_0 ${RADIUM_BUILD_LIBXCB:-1} ; then
		
        rm -fr xcb-proto-1.13/
        tar xvjf xcb-proto-1.13.tar.bz2
        cd xcb-proto-1.13/
        mkdir install
        ./configure --prefix=`pwd`/install PYTHON=$PYTHONEXE
        make -j`nproc`
        make install
        cd ..
        
        rm -fr libxcb-1.13
        tar xvjf libxcb-1.13.tar.bz2 
        cd libxcb-1.13
        #patch -p1 <../libxcb-1.12.patch
        export XCBPROTO_LIBS=`pwd`/../xcb-proto-1.13/install/lib # don't append to PKG_CONFIG_PATH because of set -u (or use default args)
        export XCBPROTO_CFLAGS="$CFLAGS"
        CFLAGS="$CFLAGS" CPPFLAGS="$CPPFLAGS" CPPFLAGS="$CXXFLAGS" ./configure PYTHON=$PYTHONEXE
        CFLAGS="$CFLAGS" CPPFLAGS="$CPPFLAGS" CPPFLAGS="$CXXFLAGS" make -j`nproc`
        cd ..
		
    fi
}

if [[ "${BASH_SOURCE[0]}" == "$0" ]] ; then

	setup_build_environment

	source ./build_python27.sh

	build_faust
	build_qhttpserver
	build_gc
	build_fluidsynth
	build_python27
	build_qscintilla # Note: Linking fails on Mac. Just ignore it.

	if uname -s |grep Linux ; then
		if ! arch |grep -e arm -e aarch64 ; then
		    build_libpds
		fi
		build_xcb
		echo "Finished compiling libpds and xcb" # need this line to avoid script failing if all the lines above are commented out.
	fi

	build_libpd
	build_pd_externals
	echo "Finished building libpd and pd externals" # need this line to avoid script failing if the line above is commented out.
	
	if uname -s |grep Linux ; then
		if ! is_0 $INCLUDE_PD2DEV ; then
			build_tcltk_wish_linux
			echo "Finished installing the antialiased Tcl/Tk wish"
		fi
	elif uname -s |grep Darwin ; then
		if ! is_0 $INCLUDE_PD2DEV ; then
			build_tcltk_wish_darwin
			echo "Finished building the Tcl/Tk Wish.app"
		fi
	fi


	touch deletemetorebuild
fi

echo "Success"
