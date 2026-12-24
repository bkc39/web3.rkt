# The package catalog's build server.  Run in its image:
#   pkg-build.sh install   with /racket.sh, its installer, and /web3, the sources
#   pkg-build.sh test      with no network
# Unlike the server, the install has the network, to fetch the dependencies,
# and the tests run where the package was installed, not on a new machine.
set -eu
export PLTUSERHOME=/home/root//user PLT_PKG_BUILD_SERVICE=1 CI=true
export PLT_INFO_ALLOW_VARS=';PLT_PKG_BUILD_SERVICE' PLTCOMPILEDROOTS=/home/root//zo:

raco() {
  cd /home/root/racket
  bin/racket -MCR /home/root//zo: -l- raco "$@"
}

case "$1" in
  install)
    sh /racket.sh --in-place --dest /home/root/racket > /dev/null
    # The installer's compiled files are machine-independent.  The server
    # makes the machine-specific ones first.  Without them the install fails
    # on tests/logged-eval.rkt ("unknown module").
    raco setup --recompile-only
    raco pkg install --batch --jobs 2 -u --auto \
      --catalog https://pkg-build.racket-lang.org/server/built/catalog/ --copy /web3
    ;;
  test)
    raco test --jobs 2 --drdr --package web3
    ;;
  *)
    exit 2
    ;;
esac
