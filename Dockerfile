# ─── Stage 1: Build ──────────────────────────────────────────────────────────
# Builds tyr together with its three submodules (Rsem, NativeSem, rstt) as one
# dune workspace. Only sstt and MLsem come from opam; rstt, rsem and r-c-typing
# are the submodules, so `opam install . --deps-only` is never run here -- it
# would fail (those three are not in the default repository) and, worse, would
# install an rstt next to the workspace one and shadow it.
# The `deps` stage is the toolchain alone (opam packages, tree-sitter); CI
# builds it on its own and runs the tests in it, on the checked-out sources.
FROM ocaml/opam:ubuntu-22.04-ocaml-5.5 AS deps

USER root
RUN apt-get update && apt-get install -y \
    build-essential curl bc git \
    libgmp-dev pkg-config \
    libssl-dev libcurl4-openssl-dev \
    nodejs \
    && rm -rf /var/lib/apt/lists/*

USER opam
WORKDIR /home/opam

# libcurl's development files come from apt above (the OpenSSL variant, the
# one the runtime stage has), but opam's conf-libcurl asks for the GnuTLS one,
# which conflicts with it. Without this, every opam command, r-parser's own
# `opam install --deps-only` included, would refuse or remove curl.
ENV OPAMNODEPEXTS=1

# Rust is required by tree-sitter-cli during the r-parser build.
RUN curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs \
      | sh -s -- -y --no-modify-path
ENV PATH="/home/opam/.cargo/bin:${PATH}"

# Pins of the set-theoretic stack. Keep in sync with nativesem's ci.yml and
# Dockerfile: tyr builds NativeSem and Rsem in one process, so they must agree.
ARG SSTT_REF=33c39aeee2676f5c5c6d6c61a5a1edba862292db
ARG MLSEM_REF=5af789af36043fb7e0488e76c767753425cb7d21
ARG BISECT_PPX_REF=984a92a79e7c97563f46caf268a9ce01bc48c3af

RUN opam update --yes && eval $(opam env) && \
    opam pin add sstt      "git+https://github.com/E-Sh4rk/sstt.git#${SSTT_REF}" --yes --no-action --ignore-pin-depends && \
    opam pin add sstt-repl "git+https://github.com/E-Sh4rk/sstt.git#${SSTT_REF}" --yes --no-action --ignore-pin-depends && \
    opam pin add sstt-bin  "git+https://github.com/E-Sh4rk/sstt.git#${SSTT_REF}" --yes --no-action --ignore-pin-depends && \
    for pkg in mlsem-types mlsem-common mlsem-system mlsem-lang mlsem; do \
      opam pin add "$pkg" "git+https://github.com/E-Sh4rk/MLsem.git#${MLSEM_REF}" --yes --no-action --ignore-pin-depends; \
    done && \
    # bisect_ppx's last release (2.8.3) wants cmdliner < 2, which the r-parser
    # build below upgrades to 2.x, and neither it nor its master builds with
    # ppxlib >= 0.36, while OCaml 5.5 needs ppxlib >= 0.38. Its PR #448
    # (ppxlib 0.36, still open) is in a fork, adapted to OCaml 5.5, which also
    # has master's cmdliner 2 support. ppxlib is pinned to a version that
    # supports OCaml 5.5, so that no later opam call changes it.
    opam pin add bisect_ppx "git+https://github.com/Kakadu/bisect_ppx_ng.git#${BISECT_PPX_REF}" --yes --no-action && \
    opam pin add ppxlib 0.38.0 --yes --no-action && \
    # Everything the four projects need that opam knows about, explicitly:
    # rstt-repl wants menhir, rstt zarith, r-c-typing ppx_inline_test and
    # (through its c-parser) atdgen; rstt's tests want ppx_expect and
    # qcheck-core (its property-based round-trip test); tyr yojson
    # and curl (its LLM client; cf. OPAMNODEPEXTS above); CI's coverage job
    # bisect_ppx.
    opam install --yes --ignore-pin-depends \
      ocamlfind dune cmdliner menhir zarith ppx_inline_test ppx_expect qcheck-core \
      yojson curl atdgen atdgen-runtime bisect_ppx \
      sstt sstt-repl mlsem-types mlsem-common mlsem-system mlsem-lang mlsem

# r-parser provides tree-sitter. Its opam file has empty build/install
# sections: the pin only satisfies the dependency, the files come from its own
# `dune install`. That is why this block comes AFTER the last `opam install`
# above -- any later `opam install` may replace the entry with the public
# tree-sitter package, which has no `run` sublibrary.
RUN git clone "https://github.com/E-Sh4rk/r-parser.git" r-parser && \
    cd r-parser && \
    sed -i 's|git@github.com:|https://github.com/|' .gitmodules && \
    git submodule sync && \
    export CARGO_TARGET_DIR="$PWD/core/downloads/tree-sitter/target" && \
    opam exec -- bash -c "make update && make setup" && \
    opam exec -- bash -c "make" && \
    cd core && \
    opam exec -- bash -c "opam pin add tree-sitter . --kind=path --yes" && \
    opam exec -- dune install --prefix=$(opam var prefix) && \
    # Fail here, loudly, rather than at link time.
    test -f "$(opam var lib)/tree-sitter/dune-package" && \
    opam exec -- ocamlfind list | grep -q "tree-sitter.run" && \
    # ... and that the opam solving above left bisect_ppx and curl in place.
    opam exec -- ocamlfind list | grep -q "^bisect_ppx " && \
    opam exec -- ocamlfind list | grep -q "^curl "

ENV TREESITTER_INCDIR="/home/opam/r-parser/core/tree-sitter/include"
ENV TREESITTER_LIBDIR="/home/opam/r-parser/core/tree-sitter/lib"
ENV LD_LIBRARY_PATH="/home/opam/r-parser/core/tree-sitter/lib"

FROM deps AS builder

# The whole workspace, submodules included (.dockerignore keeps them).
COPY --chown=opam:opam . /home/opam/tyr/
WORKDIR /home/opam/tyr
# Not the default alias: that would pull in every .expected diff rule.
RUN eval $(opam env) && dune build bin/main.exe

# ─── Stage 2: Runtime ────────────────────────────────────────────────────────
FROM ubuntu:22.04

ENV DEBIAN_FRONTEND=noninteractive
ENV TZ=Etc/UTC

# R comes from CRAN's Ubuntu repository, and the CRAN packages from r2u
# (https://eddelbuettel.github.io/r2u): binaries, with their system
# dependencies, so that r-typing can install the packages it fuzzes and what
# they depend on without compiling it all. Jammy's own R is 4.1.
RUN apt-get update && apt-get install -y --no-install-recommends \
      wget ca-certificates gnupg \
    && wget -q -O /etc/apt/trusted.gpg.d/cranapt_key.asc \
         https://eddelbuettel.github.io/r2u/assets/dirk_eddelbuettel_key.asc \
    && echo "deb [arch=amd64] https://r2u.stat.illinois.edu/ubuntu jammy main" \
         > /etc/apt/sources.list.d/cranapt.list \
    && wget -q -O /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc \
         https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc \
    && echo "deb [arch=amd64] https://cloud.r-project.org/bin/linux/ubuntu jammy-cran40/" \
         > /etc/apt/sources.list.d/cran_r.list \
    && printf 'Package: *\nPin: release o=CRAN-Apt Project\nPin: release l=CRAN-Apt Packages\nPin-Priority: 700\n' \
         > /etc/apt/preferences.d/99cranapt \
    && rm -rf /var/lib/apt/lists/*

# gcc + libc6-dev: the checker preprocesses the package's real `#include <...>`
# and asks the system compiler where its headers live.
# libcurl4-openssl-dev, libssh-dev: the headers of the libraries curl and ssh
# link to; without them their calls of the library are unbound, and the types
# the library declares (ssh's [ssh_session]...) unknown. (The other dashboard
# packages bundle their libraries.)
# r-cran-jsonlite: r-typing's parse_output.R reads the JSONL report, and the
# fuzzing harness writes JSON with it.
# universal-ctags: r-typing's per-package pages locate definitions with it.
# r-cran-pak: `tyr --recursive` downloads the sources of the dependencies
# with it (scripts/recursive.R).
# For fuzzing: r-base-dev and gfortran build the packages' native code;
# r-cran-bspm makes install.packages take r2u's binaries, once enabled
# (bspm::enable(); not in Rprofile.site, which every Rscript, the harness
# included, would then load); bubblewrap is the sandbox the calls run in.
RUN apt-get update && apt-get install -y --no-install-recommends \
    libstdc++6 bc git parallel \
    gcc libc6-dev libcurl4-openssl-dev libssh-dev \
    r-base-core r-base-dev gfortran r-cran-jsonlite r-cran-bspm r-cran-pak \
    python3-dbus python3-gi python3-apt \
    universal-ctags bubblewrap \
    && rm -rf /var/lib/apt/lists/*

# Keep the _build/default/bin/main.exe path run_one_package.sh expects.
RUN mkdir -p /checker/_build/default/bin
COPY --from=builder /home/opam/tyr/_build/default/bin/main.exe /checker/_build/default/bin/main.exe

# NativeSem's R-C-API signatures, found among the ancestors of the CWD; and the
# base R prelude the R side is checked against (Rsem's signatures).
COPY --from=builder /home/opam/tyr/external/nativesem/types /checker/types
COPY --from=builder /home/opam/tyr/external/Rsem/sigs/base.R /home/opam/tyr/external/Rsem/sigs/stats.R /home/opam/tyr/external/Rsem/sigs/utils.R /home/opam/tyr/external/Rsem/sigs/methods.R /checker/prelude/

# The fuzzing harness, where --fuzz-harness looks by default: fuzz/ next to
# the binary's bin/.
COPY --from=builder /home/opam/tyr/fuzz/harness.R /home/opam/tyr/fuzz/describe.R \
     /checker/_build/default/fuzz/

# The driver of --recursive, where tyr looks by default: scripts/ next to the
# binary's bin/.
COPY --from=builder /home/opam/tyr/scripts/recursive.R /checker/_build/default/scripts/

COPY --from=builder /home/opam/r-parser/core/tree-sitter/lib/libtree-sitter.so* /usr/local/lib/
RUN ldconfig

# Consumed by scripts/run_one_package.sh in r-typing.
ENV CHECKER_DIR=/checker
ENV CHECKER=/checker/_build/default/bin/main.exe
ENV TS_LIB_DIR=/usr/local/lib
ENV TYR_PRELUDE=/checker/prelude/base.R
ENV TYR_FUZZ_HARNESS=/checker/_build/default/fuzz

# Provenance: which commits this image was built from, and whether the
# submodules were at their pinned SHAs or refreshed to their branches. The
# binary copies the environment variables into its `run` record; the file is
# for r-typing's record_checker_version.sh.
ARG TYR_SHA=unknown
ARG RSEM_SHA=unknown
ARG NATIVESEM_SHA=unknown
ARG RSTT_SHA=unknown
ARG PINNED=true
ARG SUBJECT=
ENV TYR_SHA=${TYR_SHA} RSEM_SHA=${RSEM_SHA} NATIVESEM_SHA=${NATIVESEM_SHA} RSTT_SHA=${RSTT_SHA} TYR_PINNED=${PINNED}
RUN printf '{"tyr":"%s","rsem":"%s","nativesem":"%s","rstt":"%s","pinned":%s,"subject":"%s","built_at":"%s"}\n' \
      "$TYR_SHA" "$RSEM_SHA" "$NATIVESEM_SHA" "$RSTT_SHA" "$PINNED" "$SUBJECT" "$(date -u +%FT%TZ)" \
      > /checker/provenance.json

WORKDIR /checker
