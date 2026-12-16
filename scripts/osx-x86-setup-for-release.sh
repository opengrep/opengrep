#!/usr/bin/env bash
set -eux

export OPAMYES=true

OPAM_VERSION=2.6.1
LIBEV_VERSION=4.33
LIBEV_SHA256=507eb7b8d1015fbec5b935f34ebed15bf346bed04a11ab82b8eee848c4205aea

REPO_ROOT="$(pwd)"
OPAM_DIR="${RUNNER_TEMP}/opam"
LIBEV_PREFIX="${RUNNER_TEMP}/libev"

OPAM_BIN="opam-${OPAM_VERSION}-x86_64-macos"
OPAM_URL="https://github.com/ocaml/opam/releases/download/${OPAM_VERSION}"
mkdir -p "${OPAM_DIR}/bin" "${OPAM_DIR}/download"
cd "${OPAM_DIR}/download"
curl -fsSL "${OPAM_URL}/${OPAM_BIN}" -o "${OPAM_BIN}"
curl -fsSL "${OPAM_URL}/${OPAM_BIN}.sig" -o "${OPAM_BIN}.sig"
curl -fsSL https://opam.ocaml.org/opam-dev-pubkey.pgp -o opam-dev-pubkey.pgp
GNUPG_HOME="$(mktemp -d)"
gpg --homedir "${GNUPG_HOME}" --batch --quiet --import opam-dev-pubkey.pgp
gpg --homedir "${GNUPG_HOME}" --batch --verify "${OPAM_BIN}.sig" "${OPAM_BIN}"
rm -rf "${GNUPG_HOME}"
install -m 0755 "${OPAM_BIN}" "${OPAM_DIR}/bin/opam"
cd "${REPO_ROOT}"
export PATH="${OPAM_DIR}/bin:${PATH}"
echo "${OPAM_DIR}/bin" >> "${GITHUB_PATH}"

LIBEV_TARBALL="libev-${LIBEV_VERSION}.tar.gz"
LIBEV_BUILD="$(mktemp -d)"
cd "${LIBEV_BUILD}"
curl -fsSL "https://dist.schmorp.de/libev/${LIBEV_TARBALL}" -o "${LIBEV_TARBALL}"
echo "${LIBEV_SHA256}  ${LIBEV_TARBALL}" | shasum -a 256 -c -
tar xzf "${LIBEV_TARBALL}"
cd "libev-${LIBEV_VERSION}"
./configure --prefix="${LIBEV_PREFIX}" --disable-shared
make
make install
cd "${REPO_ROOT}"
rm -rf "${LIBEV_BUILD}"
echo "SEMGREP_LIBEV_ARCHIVE_PATH=${LIBEV_PREFIX}/lib/libev.a" >> "${GITHUB_ENV}"

opam init --no-setup --bare

brew uninstall --force tree-sitter

SWITCH_NAME="${1:-5.5.1}"

if opam switch "${SWITCH_NAME}" 2>/dev/null; then
    echo "Switch ${SWITCH_NAME} exists, continuing"
else
    echo "Switch ${SWITCH_NAME} doesn't yet exist, creating..."
    opam switch create "${SWITCH_NAME}"
    opam switch "${SWITCH_NAME}"
fi
eval "$(opam env)"

LIBRARY_PATH="${LIBEV_PREFIX}/lib" make install-deps-for-semgrep-core

echo "PKG_CONFIG_PATH=$(pwd)/libs/ocaml-tree-sitter-core/tree-sitter/lib/pkgconfig:${PKG_CONFIG_PATH+"${PKG_CONFIG_PATH}"}" >> "$GITHUB_ENV"
