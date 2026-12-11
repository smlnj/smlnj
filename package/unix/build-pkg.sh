#!/bin/sh
#
# COPYRIGHT (c) 2026 The Fellowship of SML/NJ (https://smlnj.org)
# All rights reserved.
#
# Script to build a single tarball for Unix/Linux systems
#
# usage:
#	build-pkg.sh [ options ] [ <version> ]
#
# This script builds a self-contained compressed tarfile that can be used
# to build the development version of SML/NJ.  The tarfile contains the
# boot files needed to bootstrap the compiler.
#

CMD="build-pkg.sh"
GITHUB_URL="git@github.com:smlnj/smlnj.git"
DISTROOT=smlnj
ARCH="none"
VERSION=none
VERBOSE=""
CLEANUP=yes

ROOT=$(pwd)

cleanup () {
  if [ x"$CLEANUP" = xyes ] ; then
    cd "$ROOT" || exit 1
    rm -rf $DISTROOT
  fi
}

usage() {
  echo "usage: build-pkg.sh [ options ] [ <version> ]"
  echo "  options:"
  echo "    -h            -- print this message"
  echo "    -arch <arch>  -- specify architecture for boot files"
  echo "    -verbose      -- enable messages that document the packaging process"
  echo "    -no-clean     -- do not remove the source tree after packaging"
  exit $1
}

complain() {
  echo "$CMD [Error]: $*"
  cleanup
  exit 1
}

vsay() {
  if [ x"$VERBOSE" = x-verbose ] ; then
    echo "$CMD: $*"
  fi
}

make_tarball() {
  case `uname -s` in
    Darwin) TARFLAGS="--no-mac-metadata $TARFLAGS" ;;
  esac
  vsay "tar $TARFLAGS -czf \"$1\" \"$2\""
  tar $TARFLAGS -czf "$1" "$2" || exit 1
}

# process command-line arguments
#
while [ "$#" != "0" ] ; do
  arg=$1; shift
  case $arg in
    -h) usage 0 ;;
    -arch)
      if [ "$#" = "0" ] ; then
        usage 1
      fi
      case $1 in
        arm|arm64|aarch64) ARCH="arm64" ;;
        i386|x86-64|x86_64|amd64) ARCH="amd64" ;;
        *) complain "unknown architecture '$1'" ;;
      esac
      shift
      ;;
    -no-clean) CLEANUP="no" ;;
    -verbose) VERBOSE="-verbose" ;;
    -*) usage 1 ;;
    *) VERSION=$arg ; break ;;
  esac
done

if [ $# != 0 ] ; then
  usage 1
fi

# determine the architecture (if necessary)
#
if [ x"$ARCH" = xnone ] ; then
  case `uname -p` in
    i386|x86_64|amd64) ARCH=amd64 ;;
    arm|aarch64) ARCH=arm64 ;;
    *)
      complain "unknown architecture"
    ;;
  esac
fi
BOOT_ARCHIVE=boot.$ARCH-unix

# first we need to download the source from GitHub
#
if [ -d $DISTROOT ] ; then
  complain "please remove $DISTROOT first"
fi

# clone the sources
if [ x"$VERSION" != xnone ] ; then
  BRANCH="--branch v$VERSION"
fi
vsay "git clone --depth 1 --recurse-submodules $BRANCH $GITHUB_URL"
git clone --depth 1 --recurse-submodules $BRANCH $GITHUB_URL
if [ "$?" != 0 ] ; then
  complain "unable to download source from GitHub"
fi

# switch to the cloned source directory
#
cd "$DISTROOT" || exit 1

# remove stuff that we do not need
#
# support directories
rm -rf github-scripts package
# Git/GitHub metadata
rm -rf .git .gitignore .gitmodules .github
rm -rf runtime/llvm*/.git runtime/llvm*/.gitignore runtime/llvm*/.github
# the development subdirectory for the SML/NJ Library
rm -rf smlnj-lib/Dev

# get the version from the source code
#
if [ ! -r config/version ] ; then
  complain "config/version is missing"
fi
CONFIG_VERSION=$(cat config/version)

if [ x"$VERSION" = xnone ] ; then
  # get version number from source
  VERSION=$CONFIG_VERSION
elif [ x"$VERSION" != x"$CONFIG_VERSION" ] ; then
  echo "$CMD [Error]: version in config/version is $CONFIG_VERSION"
  cleanup
  exit 1
fi

# get the bootfiles
#
if ! config/fetch.sh . "$BOOT_ARCHIVE" ; then
  echo "$CMD: [Error]: unable to fetch boot files"
  cleanup
  exit 1
fi

# package up the source tree as a compressed tar file
#
cd "$ROOT" || exit 1
make_tarball smlnj-$ARCH-unix-$VERSION.tgz smlnj

cleanup
