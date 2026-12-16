# Building and packaging on Arch Linux

The pinned native dependencies need compatibility adjustments with newer CMake
and C++ toolchains. Use the source-tree wrapper so the adjustments survive a
clean dependency fetch. Do not commit generated files from `_build`.

## Prerequisites

Use the Erlang/OTP version supported by the node checkout and its OTP patches;
`minimum_otp_vsn` does not establish compatibility with every newer OTP release.
The build host needs the usual Aeternity native build dependencies, plus Bash,
Python 3, Git and CMake. Packaging additionally needs FPM on PATH and a registered
`rebar3_pkg` plugin containing the accompanying fixes.

This contribution does not select a plugin repository, version or new dependency
revision. Before merging packaging support, the maintainer must add an immutable
`rebar3_pkg` plugin pin to the project's existing plugin configuration, using its
actual upstream repository and reviewed commit. The uploaded configuration did
not contain that declaration. Do not use an invented URL or a moving branch.

## Build

```bash
scripts/build-arch.sh release
scripts/build-arch.sh package --version "$(cat VERSION)"
```

For development compilation:

```bash
AETERNITY_BUILD_PROFILE=default scripts/build-arch.sh compile
```

The wrapper fetches Rebar dependencies first. When necessary it initialises the
RocksDB binding's pinned Git submodules. It then runs `prepare-rocksdb.py` against
that profile's binding directory and invokes the selected Rebar provider. The
helper fails explicitly if the expected vendored headers are absent; it does not
silently proceed with a changed dependency layout. Fetching and native compilation
against the real pinned dependency remain integration checks for the PR.

The helper adds `<cstdint>` only where missing in:

- `db/blob/blob_file_meta.h`
- `include/rocksdb/trace_record.h`
- `include/rocksdb/trace_record_result.h`

These are the three headers identified by the supplied compiler logs. It also
updates the CMake policy minimum in existing dependency caches while preserving
other flags and object files. `CMAKE_POLICY_VERSION_MINIMUM=3.5` is inherited by
new CMake invocations. A user-specified policy is accepted; an already higher
cached policy is not lowered. There is no blanket C++ warning suppression.

The root Rebar override suppresses only `nowarn_deprecated_catch` diagnostics for
the pinned redbug dependency. The existing bear override is retained.

This is a downstream compatibility workaround. The long-term fix is to upstream
the missing includes and CMake policy updates to the native dependency, then
advance the pinned dependency through normal review.

## Package behavior

The production profile bundles ERTS and uses a non-development release. The Arch
FPM target packages `_build/prod/rel/aeternity` under `/opt/aeternity`; final output
is under `_build/pkg/arch`. No system Erlang runtime dependency is declared.

The dependency list in `rebar.config` is a baseline, not a measured inventory of
ELF dependencies. Verify it against the built ERTS and NIF libraries. Confirm
package license and maintainer metadata against the source checkout before
publishing; these values are not fabricated in this contribution.

`systemd_unit=false` explicitly selects a release-only package. It does not create
an account, a command symlink, node configuration or a systemd service; it does
not start a node. Service provisioning is a separate operator decision. To opt
in, set `systemd_unit` to an existing unit file and supply reviewed `postinst_d`
hooks if needed. A service unit alone does not create its configured service user.
The patched FPM path installs vendor units under `/usr/lib/systemd/system`.

The FPM path no longer needs the Arch PKGBUILD templates. `fpm=false` retains the
existing template/scaffold workflow, whose template files were not supplied or
changed. Use the FPM path for this contribution.

## Validation

```bash
python3 -m unittest discover -s test -p 'test_prepare_rocksdb.py'
python3 -m unittest discover -s test -p 'test_build_arch.py'
bash -n scripts/build-arch.sh
```

Before merging, perform a fresh dependency build on Arch using the supported OTP,
run the plugin's EUnit tests, and inspect the built package with `pacman -Qip` and
`pacman -Qlp`. Confirm runtime dependencies and that package contents contain no
build-host symlinks, node keys or chain database. A full node build/package install
was not performed while preparing these changes.

References:

- https://cmake.org/cmake/help/latest/envvar/CMAKE_POLICY_VERSION_MINIMUM.html
- https://fpm.readthedocs.io/en/latest/cli-reference.html
