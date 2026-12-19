+++
title = "listing all nixpkgs packages"
date = "December 30, 2023"
tags = ["nixpkgs", "bug"]
root = "http://trofi.github.io"
+++

## Intro

`nixpkgs` provides [a lot of packages](https://repology.org/repository/nix_unstable).
Today `repology.org` says it's `106937` packages for `89083` projects.

As I understand it `repology` `project` means upstream project name.
If we pick `python:networkx` `repology` name then `nixpkgs` provides a
few versions of `networkx` for each python version:

```
$ nix-env -qa | grep networkx
python3.10-networkx-3.1
python3.11-networkx-3.1
```

But what if I tell you the above number is only a minor subset of package
definitions hiding in `nixpkgs`? You could easily access packages like
`python3.12-networkx-3.1`, `python3.10-networkx-3.1` or even
`python3.11-networkx-3.1-riscv64-unknown-linux-gnu`. None of them are
listed on `repology`.

Abundance of various package flavors like this one is a well-known fact 
for a seasoned user of `nixpkgs`.

A few days ago I attempted to update `autoconf` from `2.71` to `2.72`
version. It's supposed to be a minor maintenance release without
many breaking changes. To make sure I don't break too much I attempted
to validate that all the packages that somehow use `autoconf` are still
building correctly.

## On attributes and package names

`NixOS` and `nixpkgs` users almost never deal with exact package names:
resolving a package name to package definition is slow and ambiguous.
Instead, `nixpkgs` encourages users to use "attribute names" using
`nix`-language level constructs.

For example, `python3.11-networkx-3.1` would have a name of
`python3Packages.networkx` on my system. The same package also has quite
a few aliases:

- `python311Packages.networkx`
- `python3.pkgs.networkx`
- `python311.pkgs.networkx`

Each of them evaluates to the same package definition. An example
`nix repl` session to make sure it's still true:

```
$ nix repl -f '<nixpkgs>'

nix-repl> python3Packages.networkx
«derivation /nix/store/659allxmdwqxr4zmg03z8wqyizlsdmgh-python3.11-networkx-3.1.drv»

nix-repl> python311Packages.networkx
«derivation /nix/store/659allxmdwqxr4zmg03z8wqyizlsdmgh-python3.11-networkx-3.1.drv»

nix-repl> python311.pkgs.networkx
«derivation /nix/store/659allxmdwqxr4zmg03z8wqyizlsdmgh-python3.11-networkx-3.1.drv
```

The `.drv` files have identical hash part which means all the names are
equivalent when used as is.
Simpler examples of attributes are `re2c` and `gnugrep`. More complex
ones are `python3Packages.ninja`, `linuxPackages_latest.kernel.configfile` and
`pkgsCross.riscv64.re2c`.

Thus, to answer a question of what packages should I test after
`autoconf` upgrade I would prefer to get attribute names instead of
package names.

## Poor man's reverse dependency lookup

I routinely do package updates that touch many packages indirectly.
To get a list of impacted packages `nixpkgs` provides a
[`maintainers/scripts/rebuild-amount.sh` script](https://github.com/NixOS/nixpkgs/blob/master/maintainers/scripts/rebuild-amount.sh).

It instantiates all the known to hydra attributes into `.drv` files and
checks changed hashes before and after the change. This diff is our
impact. Script's typical output looks like that:

```
$ time ./maintainers/scripts/rebuild-amount.sh --print HEAD^
Estimating rebuild amount by counting changed Hydra jobs (parallel=unset).
     32 x86_64-darwin
     63 x86_64-linux

          asciidoc-full-with-plugins.x86_64-darwin  dist=/nix/store/...-asciidoc-full-with-plugins-10.2.0-dist;/nix/store/...-asciidoc-full-with-plugins-10.2.0
          asciidoc-full-with-plugins.x86_64-linux   dist=/nix/store/...-asciidoc-full-with-plugins-10.2.0-dist;/nix/store/...-asciidoc-full-with-plugins-10.2.0
          asciidoc-full.x86_64-darwin               dist=/nix/store/...-asciidoc-full-10.2.0-dist;/nix/store/...-asciidoc-full-10.2.0
          asciidoc-full.x86_64-linux                dist=/nix/store/...-asciidoc-full-10.2.0-dist;/nix/store/...-asciidoc-full-10.2.0
          auto-multiple-choice.x86_64-darwin        /nix/store/...-auto-multiple-choice-1.6.0
          auto-multiple-choice.x86_64-linux         /nix/store/...-auto-multiple-choice-1.6.0
          bicgl.x86_64-darwin                       /nix/store/...-bicgl-unstable-2018-04-06
          bicgl.x86_64-linux                        /nix/store/...-bicgl-unstable-2018-04-06
          bicpl.x86_64-darwin                       /nix/store/...-bicpl-unstable-2020-10-15
          bicpl.x86_64-linux                        /nix/store/...-bicpl-unstable-2020-10-15
          cantor.x86_64-linux                       /nix/store/...-cantor-23.08.4
          clevis.x86_64-linux                       man=/nix/store/...-clevis-19-man;/nix/store/...-clevis-19
          conglomerate.x86_64-darwin                /nix/store/...-conglomerate-unstable-2017-09-10
          ...
          netpbm.x86_64-darwin                                                                     bin=/nix/store/...-netpbm-11.4.4-bin;dev=/nix/store/...-netpbm-11.4.4-dev;/nix/store/...-netpbm-11.4.4
          netpbm.x86_64-linux                                                                      bin=/nix/store/...-netpbm-11.4.4-bin;dev=/nix/store/...-netpbm-11.4.4-dev;/nix/store/...-netpbm-11.4.4

          ...
...
real    6m38,854s
user    6m19,604s
sys     0m17,102s
```

Here I changed `netpbm` package in `HEAD` commit and that caused the
rebuild of `63` `x86_64-linux` packages (and `32` `x86_64-darwin` ones).
In this case rebuilding all `63` of them is not a big deal.
But even here some of the packages are probably not worth testing.
`netpbm` has something to do with image formats and `cleavis` is about
the encryption. I would guess `cleavis` would not be impacted by the
update at all.
It would be nice to find all **direct** users of `netpbm` instead and
rebuild those.

The very first topic I created on `NixOS discourse` was about
[reverse dependencies lookup](https://discourse.nixos.org/t/how-do-you-find-reverse-dependencies/15057).
I was a bit surprised there was no standard tool like that and wrote a
hack to do it:

```nix
# use as:
#    import ./arevdeps.nix linuxHeaders pkgs lib
revdepAttr: pkgs: lib:
let isDrv = v: (builtins.tryEval v).success && lib.isDerivation v;
    # skip broken and unsupported packages on this system in a very crude way:
    safeReadFile = df: let c = builtins.tryEval (builtins.readFile df); in if c.success then c.value else "";
    fastHasEntry = i: s: s != builtins.replaceStrings [i] ["<FOUND-HERE>"] s;
    sInDrv = s: d: fastHasEntry s (safeReadFile d.drvPath);
    rdepInDrv = rdep: d: builtins.any (s: sInDrv s d)
                                      (builtins.map (o: rdep.${o}.outPath) rdep.outputs);
    matchedPackages = lib.filterAttrs (n: d: isDrv d && rdepInDrv revdepAttr d)
                                      pkgs;
in builtins.attrNames matchedPackages
```

It's a bit wordy (not much `nix` experience by then) but it's idea is
simple: find references to a searched package via it's `.drv` path by
looking at `.drv` files created from attributes in `<nixpkgs>` object.
Let's try to look up `netpbm` against it:

```
nix-repl> import ./arevdeps.nix netpbm pkgs lib
[ "auto-multiple-choice" "bicpl" "fbcat" "foomatic-db-ppds" "fped"
  "img2pdf" "latex2html" "lilypond" "lilypond-unstable" "mup" "netpbm"
  "pcb" "pnglatex" "sng" "xplanet" "yad" ]
```

Only 16 packages!

The major caveat is that the hack does not try to descend from the top
level down to other attributes like `python3Packages.*` or
`haskellPackages.*`.

In theory you could direct the hack to specific attributes and expand
the output:

```
nix-repl> import ./arevdeps.nix netpbm pkgs.python3Packages lib
[ "img2pdf" "pnglatex" ]
```

In practice it's not very convenient and I never did it. The command
already takes a while to run and running it multiple times is no fun.
I decided to extend initial script to handle nested attributes.

## Naive attempt to extend the hack

In theory it's one small extension: add a tiny amount of code to descend
into child attributes and you are done.
Sounds good, did not work.
The result started crashing on various syntax errors in various
`nixpkgs` files. When I worked syntax errors around `nix` ate `100GB` of `RAM`
and crashed without producing the result.
I'll spare you the implementation details of a modified script.

Unbounded `RAM` usage is very unfortunate as the script in theory could
run in constant space. It's not very simple in practice as `nix` uses
[`boehm-gc`](https://en.wikipedia.org/wiki/Boehm_garbage_collector) to
control its heap usage. I'm not sure a single loaded `<nixpkgs>` tree
allows for any garbage collection of `.drv` files.
I filed <https://github.com/NixOS/nix/issues/9671> issue to see if there
are any obvious references `nix` could remove to make garbage collection
more efficient.
But in the shorter term I had to try something else.

## A step back: just list all the attributes

I realized there are multiple problems with my hack and I attempted to
solve a simpler problem. I wanted to just list all the available
attributes in `<nixpkgs>`. Ideally not just those known to `hydra` CI
builder but the ones hiding in `pkgsCross` in other places.

**Quiz question**: how hard is it to get a list of such attributes to
explore?

Getting an attribute list of a single set is trivial via single call of
`lib.attrNames`:

```
$ nix repl -f '<nixpkgs>'

nix-repl> lib.take 4 (lib.attrNames pkgs)
[ "AAAAAASomeThingsFailToEvaluate" "AMB-plugins" "ArchiSteamFarm" "AusweisApp2" ]

nix-repl> lib.length (lib.attrNames pkgs)
20059
```

The problem is that some of the attributes are neither derivations not
attribute sets:

```
nix-repl> pathsFromGraph
/nix/store/jp811zl7njhg1g59x95dgqs4rddgr7xz-source/pkgs/build-support/kernel/paths-from-graph.pl
```

Luckily it's easy to introspect value type via predefined predicates:

```
nix-repl> lib.isPath pkgs.pathsFromGraph
true

nix-repl> lib.isDerivation re2c
true

nix-repl> lib.isAttrs pkgsCross
true
```

Another problem is that some of attribute values don't evaluate
successfully. Sometimes intentionally:

```
nix-repl> pkgs.AAAAAASomeThingsFailToEvaluate
error:
       … while calling the 'throw' builtin

         at /nix/store/jp811zl7njhg1g59x95dgqs4rddgr7xz-source/pkgs/top-level/all-packages.nix:106:36:

          105|   ### Evaluating the entire Nixpkgs naively will fail, make failure fast
          106|   AAAAAASomeThingsFailToEvaluate = throw ''
             |                                    ^
          107|     Please be informed that this pseudo-package is not the only part

       error: Please be informed that this pseudo-package is not the only part
       of Nixpkgs that fails to evaluate. You should not evaluate
       entire Nixpkgs without some special measures to handle failing
       packages, like using pkgs/top-level/release-attrpaths.nix.

nix-repl> pkgs.gccWithoutTargetLibc
error:
       … while evaluating the attribute 'gccWithoutTargetLibc'
        15967|   gccWithoutTargetLibc = assert stdenv.targetPlatform != stdenv.hostPlatform; let
       error: assertion '((stdenv).targetPlatform != (stdenv).hostPlatform)' failed
```

And sometimes entirely by accident:

```
nix-repl> pkgsLLVM.clang_6
error:
       … while evaluating the attribute 'clang_6'
       error: attribute 'clangUseLLVM' missing
```

I just need to filter out all the problematic attributes and leave only
evaluatable ones. `nix` even provides a `builtins.tryEval` just for
this case:

```
nix-repl> builtins.tryEval pkgs.AAAAAASomeThingsFailToEvaluate
{ success = false; value = false; }

nix-repl> builtins.tryEval pkgs.gccWithoutTargetLibc
{ success = false; value = false; }

nix-repl> builtins.tryEval pkgs.gcc
{ success = true; value = «derivation /nix/store/y5vq20420rg2g6h03c8x7sxzjcxphg9w-gcc-wrapper-12.3.0.drv»; }
```

Sounds easy, right? As always there is a catch:

```
nix-repl> builtins.tryEval pkgsLLVM.clang_6
error:
       error: attribute 'clangUseLLVM' missing

nix-repl> builtins.tryEval pkgsMusl.adobe-reader
       error: evaluation aborted with the following error message: 'unsupported platform for the pure Linux stdenv'
```

Not all error types can be caught by `builtins.tryEval`: only `throw`
and `aasert` calls (these are explicitly present in the call) are
catchable. The rest is considered a bug in `nix` expression and can't be
caught. I guess it's the way to signal invalid `.nix` programs.
Lack of error recovery means that I can't do attribute filtering like
in a single `nix` expression! I had 2 options:

1. Write an external script that probes for problematic attributes and
   somehow skips them.

2. Fix all the evaluation errors  in `nixpkgs` to make the naive
   filtering work.

`[1.]` would require use of `nix` as a library in one form or another.
I was lazy and tried `[2.]` first. My assumption that it was a small
list of easy to fix errors.

Here is my first version of a simple attribute lister:

```nix
# Usage example:
# $ nix-instantiate --eval --strict ~/.config/nixpkgs/lib/all-attrs.nix -I nixpkgs=$PWD

{ nixpkgs ? import <nixpkgs> {
    config = {
    };
  }
, rootAttr ? "pkgs"
, verbose ? 1 # warn

# How to pick, resource usage for me as of 2023-12-28:
# 1 - 10 seconds, ~2GB of RAM
# 2 - 2 minutes, ~25GB of RAM (unfiltered attrs)
# 3 - 5+ minutes, ~70GB+ or RAM Fails on attributes like `pkgsCross.iphone32.ammonite`
# anything else: at your risk
, maxDepth
}:

let
  # simple variables:
  lib = nixpkgs.lib;

  # logging:
  err   = s: e: lib.trace "ERROR: ${s}" e;
  warn  = s: e: if verbose >= 1 then lib.trace "WARN: ${s}" e else e;
  info  = s: e: if verbose >= 2 then lib.trace "INFO: ${s}" e else e;
  debug = s: e: if verbose >= 3 then lib.trace "DEBUG: ${s}" e else e;

  # root to start at
  root = lib.attrByPath (lib.splitString "." rootAttr)
                        (warn "did not find ${rootAttr}" {})
                        nixpkgs;
  # other helpers:
  isPrimitive = v: lib.isFunction v
                || lib.isString v
                || lib.isBool v
                || lib.isList v
                || lib.isInt v
                || lib.isPath v
                || v == null;

  go = depth: ap: v:
    let
      a = lib.showAttrPath ap;
      e = builtins.tryEval v;
      maybe_go_deeper =
        if depth >= maxDepth
        then info "too deep (depth=${toString depth}) nesting of a=${a}, stop" []
        else map (nv: go (depth + 1) (ap ++ [nv.name]) nv.value)
                 (lib.attrsToList v);
    in debug "inspecting ${a}" (
    if !e.success then info "${a} fails to evaluate" []
    else if lib.isDerivation v
    then [a]
    else if lib.isAttrs v then maybe_go_deeper
    else if isPrimitive v then []
    # should not get here
    else warn "unhandled type of ${a}" []);
in lib.flatten (go 0 [] root)
```

It's more than a page of code. It explores at most `maxDepth` attributes
deep.

Usage example:

```
$ time nix-instantiate --eval --strict ~/.config/nixpkgs/lib/all-attrs.nix -I nixpkgs=$PWD --arg maxDepth 1
...
[ "AMB-plugins" "ArchiSteamFarm" ... "zulu8" "zuo" "zwave-js-server"
  "zx" "zxcvbn-c" "zxfer" "zxing" "zxing-cpp" "zxpy" "zxtune" "zydis"
  "zyn-fusion" "zynaddsubfx" "zynaddsubfx-fltk" "zynaddsubfx-ntk" "zz"
  "zziplib" "zzuf" ]

real    0m6,587s
user    0m5,963s
sys     0m0,608s
```

Yay! It works! Note: this is just one depth level of attributes, like
`re2c`. It does not contain packages like `python3Packages.ninja`. The
run takes 2GB and 6 seconds to complete.

If we want one level deeper we can specify `--maxDepth 2`:

```
$ time nix-instantiate --eval --strict ~/.config/nixpkgs/lib/all-attrs.nix -I nixpkgs=$PWD --arg maxDepth 2
...
[ "AMB-plugins" "ArchiSteamFarm" "AusweisApp2" "BeatSaberModManager"
  ...
  "CuboCore.coreaction" "CuboCore.corearchiver" "CuboCore.corefm"
  "CuboCore.coregarage"
  ...
  "__splicedPackages.AMB-plugins" "__splicedPackages.ArchiSteamFarm"
  ...
  "pkgsLLVM.aaaaxy" "pkgsLLVM.aacgain"
  ...
  "pkgsHostTarget.zig_0_11" "pkgsHostTarget.zig_0_9"
  ...
  "zyn-fusion" "zynaddsubfx" "zynaddsubfx-fltk" "zynaddsubfx-ntk" "zz"
  "zziplib" "zzuf" ]

real    1m4,845s
user    0m58,368s
sys     0m5,910s
```

Second level also works! This time it took `25GB` and a bit more than 1
minute to print the result. There are a few issues with it: some
attribute trees like `__splicedPackages` and `pkgsHostTarget` are
redundant. We already get attributes like `python3Packages.ninja`.
But are not quite at `pkgsCross.riscv64.re2c` yet.

## Running the naive lister on larger depths

I ran the naive script above and derived the following fixes:

- [`PR#277117`](https://github.com/NixOS/nixpkgs/pull/277117):
  `netbsd.libcurses` constructed invalid type of `NIX_CFLAGS_COMPILE`.
- [`PR#276984`](https://github.com/NixOS/nixpkgs/pull/276984):
  `beam.packages.erlangR23` referred to non-existent `erlang_23`
  attribute.
- [`PR#276985`](https://github.com/NixOS/nixpkgs/pull/276985):
  `coq-kernel.launcher` used an alias instead of package name.
- [`PR#276995`](https://github.com/NixOS/nixpkgs/pull/276995):
  `haskell.packages.ghc810.mod` used non-existent `mod_0_1_2_2` attribute
  in its definition.
- [`PR#276986`](https://github.com/NixOS/nixpkgs/pull/276986):
  `dockerTools.tests.docker-tools` used an alias instead of actual name.
- [`PR#277211`](https://github.com/NixOS/nixpkgs/pull/277211):
  `nixosTests.nixops` had an unsatisfied function argument.
- [`PR#277355`](https://github.com/NixOS/nixpkgs/pull/277355):
  `stdenv` used `abort`.
- [`PR#277364`](https://github.com/NixOS/nixpkgs/pull/277364):
  `python312Packages.array-record` accessed non-existent attribute.

Getting 8 bugs just like that impressed me. I optimized lister a bit to
be able to descend into larger attribute depths and found a few more
bugs.

If you did not notice my lister script never attempted to explore any
attributes **within** derivations. If we pick a `re2c` example the
script would never get to `re2c.passthru.updateScript`.

And `passthru` are probably least tested attributes as they rarely used
by `hydra` CI. The `passthry.tests` in particular are **not** used by
`hydra` but are used by `ofborg` `GitHub` actions. And the caveat of
`ofborg` is that it rarely shows test failures as a red cross. Usually
it renders a failure as inconclusive gray. The assumption is that the
reviewer look at the underlying failure and makes a decision.

Thus, I added a knob to descend into attributes of derivations
[this way](https://github.com/trofi/nixpkgs-overlays/commit/50ed200dc06ee1b6ec8ad8ca879a9948cc85135e):

```diff
--- a/lib/all-attrs.nix
+++ b/lib/all-attrs.nix
@@ -35,6 +35,11 @@
 , maxDepth

 , ignoreCross ? true
+
+# Whether to validate every attribute within derivations themselves.
+# Most intereting fields are `passthru.tests`, but sometimes there are
+# very unusual bugs lurking. Risky but very fun!
+, ignoreDrvAttrs ? true
 }:

 let
@@ -76,11 +81,9 @@ let
     in debug "inspecting ${a}" (
     if !e.success then info "${a} fails to evaluate" []
     else if lib.isDerivation v
-    # TODO: add an option to traverse into derivations as well.
-    # Mainly to test validity of `passthru.tests`, `metadata` and
-    # similar.
-    then [a] # TODO: "++ maybe_go_deeper"
+    then [a] ++ lib.optionals (!ignoreDrvAttrs) maybe_go_deeper
     # Skip "foo = self;" attributes like `pythonPackages.pythonPackages`
+    # TODO: might skip too much.
     else if lib.isAttrs v && depth > 0 && lib.hasAttr (lib.last ap) v then info "${a} is a repeated attribute, skipping" []
     else if lib.isAttrs v then maybe_go_deeper
     else if isPrimitive v then []
```

I also had to add a few ignored paths like `nixosTests` as they require
around `1GB` of extra `RAM` per test(!) and I had to skip `pkgsCross`
as it derives too many attributes for (still!) naive script to handle.

But even with such a limited lister I managed to get to these bugs:

- [`PR#277399`](https://github.com/NixOS/nixpkgs/pull/277399):
  `bazel-watcher.bazel.tests` had a `optionalSttrs` typo instead of
  `optionalAttrs`.
- [`PR#277400`](https://github.com/NixOS/nixpkgs/pull/277400):
  `bitcoind-knots` referred to non-existent test.
- [`PR#277402`](https://github.com/NixOS/nixpkgs/pull/277402):
  `cargo` tried to pull tests for a package that does not define it.
- [`PR#277404`](https://github.com/NixOS/nixpkgs/pull/277404):
  `corosync` did not specify a test input argument that it used.
- [`PR#277408`](https://github.com/NixOS/nixpkgs/pull/277408):
  `lua-wrapper` uses non-existent attributes to define paths.
- [`PR#277420`](https://github.com/NixOS/nixpkgs/pull/277420):
  `displaylink` referred to non-existent test.
- [`PR#277434`](https://github.com/NixOS/nixpkgs/pull/277434):
  `gnupg22` incorrectly refers to the test suite.
- [`PR#277435`](https://github.com/NixOS/nixpkgs/pull/277435):
  `pisocsope.rules` looked `writeTextDir` in `lib` instead of `pkgs`.
- [`PR#277473`](https://github.com/NixOS/nixpkgs/pull/277473):
  `guacamole-client` was referring to deleted test.
- [`PR#277474`](https://github.com/NixOS/nixpkgs/pull/277474):
  `mutmut` used `testers` attribute without use.
= [`PR#277494`](https://github.com/NixOS/nixpkgs/pull/277494):
  `buildFHSEnv` did not fully handle `multiPaths = null`.
- [`PR#277512`](https://github.com/NixOS/nixpkgs/pull/277512):
  `owncast` referred to non-existent test.
- [`PR#277517`](https://github.com/NixOS/nixpkgs/pull/277517):
  `python3Packages.pypaBuildHook.tests` test referred non-existent `.nix`
  file.
- [`PR#277543`](https://github.com/NixOS/nixpkgs/pull/277543):
  `pythonInterpreters.pypy39_prebuilt` referred to deleted `pypy38`
  attribute, not `pypy39`.
- [`PR#277580`](https://github.com/NixOS/nixpkgs/pull/277580):
  `tigervnc.tests` referred to non-existent test.
- [`PR#277581`](https://github.com/NixOS/nixpkgs/pull/277581):
  `wezterm.tests` referred to commented out tests.
- [`PR#277590`](https://github.com/NixOS/nixpkgs/pull/277590):
  `devpod.tests` passed incorrect parameter to a test function.
- [`PR#277593`](https://github.com/NixOS/nixpkgs/pull/277593):
  `fakeroot.tests` passed incorrect parameter to a test function.
- [`PR#277595`](https://github.com/NixOS/nixpkgs/pull/277595):
  `findup.tests` passed incorrect parameter to a test function.
- [`PR#277600`](https://github.com/NixOS/nixpkgs/pull/277600):
  `jellyfin-ffmpeg.tests` is missing `pkg-config` annotation.
- [`PR#277617`](https://github.com/NixOS/nixpkgs/pull/277617):
  `build-support/go` code constructed inaccessible `vendorSha256`
  attribute.
- [`PR#277715`](https://github.com/NixOS/nixpkgs/pull/277715):
  `octoprint` referred to non-existent attribute in `tests`.
- [`PR#277741`](https://github.com/NixOS/nixpkgs/pull/277741):
  `pypy2Packages.attrs` refers non-existent `.nix` file.
- [`PR#277751`](https://github.com/NixOS/nixpkgs/pull/277751):
  `python3Packages.openllm`: fix `passthru` dependency references and
  fix variable shadowing.
- [`PR#277777`](https://github.com/NixOS/nixpkgs/pull/277777):
  `python3Packages.openllm-client`: fix `passthru` dependency references.
- [`PR#277788`](https://github.com/NixOS/nixpkgs/pull/277788):
  `python3Packages.openllm-core`: fix `passthru` dependency references.
- [`PR#277880`](https://github.com/NixOS/nixpkgs/pull/277880):
  `valhalla` was missing `pkgConfigModules` definition.
- [`PR#277899`](https://github.com/NixOS/nixpkgs/pull/277899):
  `zammad.src.meta` failed to evaluate due to incorrect position
  assumption: no metadata attributes were defined in the `.nix` files.
- [`PR#277973`](https://github.com/NixOS/nixpkgs/pull/277973):
  `ruff.tests` referred `ruff-lsp` alias instead of direct name.
- [`PR#277982`](https://github.com/NixOS/nixpkgs/pull/277982):
  `spark.tests`: referred to `nixosTest` alias.
- [`PR#278034`](https://github.com/NixOS/nixpkgs/pull/278034):
  `nixosTests.kernel-generic` attempted to use `bool` value as a kernel
  derivation.
- [`PR#278044`](https://github.com/NixOS/nixpkgs/pull/278044):
  `aaxtomp3`: fix invalid reference to `glibc` for non-`glibc` targets.
- [`PR#278069`](https://github.com/NixOS/nixpkgs/pull/278069):
  `haskell.packages.ghc810` refer to non-existent packages.
- [`PR#278074`](https://github.com/NixOS/nixpkgs/pull/278074):
  `haskell.packages.ghc865Binary` refer to non-existent packages.
- [`PR#278076`](https://github.com/NixOS/nixpkgs/pull/278076):
  `haskell.packages.ghc98` refer to non-existent packages.
- [`PR#278224`](https://github.com/NixOS/nixpkgs/pull/278224):
  `haskell.packages.ghcjs` lacks `llvmPackages` attribute implied by
  `ghc-8.10` packages.
- [`PR#278528`](https://github.com/NixOS/nixpkgs/pull/278528):
  `python3Packages.paddlepaddle`: unhandled error in `src` attribute
  dereference.
- [`PR#278915`](https://github.com/NixOS/nixpkgs/pull/278915):
  `nvidia-x11` unconditionally refers to `/share/` even if libraries are
  the only enabled bit.
- [`PR#278950`](https://github.com/NixOS/nixpkgs/pull/278950):
  `pythonInterpreters.pypy39_prebuilt` failed the `test` evaluation as
  it exposed unhandled `pythonAttr = null` value. The test expected a
  real object.
- [`PR#279018`](https://github.com/NixOS/nixpkgs/pull/279018):
  `systemd.tests.systemd-journal-upload` has invalid maintainer
  specified.
- [`PR#279404`](https://github.com/NixOS/nixpkgs/pull/279404):
  `llvmPackages.bintools.bintools` did not define expected
  `targetPackages`.
- [`PR#279463`](https://github.com/NixOS/nixpkgs/pull/279463):
  `stdenv.adapters`: fix `overrideLibcxx` definition.
- [`PR#280319`](https://github.com/NixOS/nixpkgs/pull/280319):
  `rubyModules` defined `gemType` via non-existent sets.
- [`PR#280470`](https://github.com/NixOS/nixpkgs/pull/280470):
  `pkgsLLVM.dmd` accessed non-existent `libgcc` attribute.
- [`PR#283737`](https://github.com/NixOS/nixpkgs/pull/283737):
  `tests.cross.sanity` referred non-existent `qt5.qutebrowser`.
- [`PR#289397`](https://github.com/NixOS/nixpkgs/pull/289397):
  `nixosTests.keepalived` defined `maintainers` attribute in an
  incorrect scope.
- [`PR#292677`](https://github.com/NixOS/nixpkgs/pull/292677):
  `distrobuilder.tests` referred renamed test attribute.
- [`PR#292762`](https://github.com/NixOS/nixpkgs/pull/292762):
  `lxc.tests` referred renamed test attribute.
- [`PR#295431`](https://github.com/NixOS/nixpkgs/pull/295431):
  `pypy27Packages.pulsar-client` dereferenced non-existent attribute.
- [`PR#295448`](https://github.com/NixOS/nixpkgs/pull/295448):
  `ttyd.tests` referred unmentioned `nixosTests`.
- [`PR#296264`](https://github.com/NixOS/nixpkgs/pull/296264):
  `python3.pkgs.openllm-core.optional-dependencies.full` referred
  renamed attribute.
- [`PR#296497`](https://github.com/NixOS/nixpkgs/pull/296497):
  `apptainer.gpuChecks.saxpy` refers the attribute from the wrong place.
- [`PR#305811`](https://github.com/NixOS/nixpkgs/pull/305811):
  `lxd.ui` is an export of non-=existent attribute.
- [`PR#305843`](https://github.com/NixOS/nixpkgs/pull/305843):
  `pypy27Packages.pluthon` used invalid form of `lib.optionals` call.
- [`PR#305925`](https://github.com/NixOS/nixpkgs/pull/305925):
  `redlib.tests` referred non-existent `nixosTests.redlib`.
- [`PR#313791`](https://github.com/NixOS/nixpkgs/pull/313791):
  `haskell.packages.ghc865Binary.exceptions` referred to missing package.
- [`PR#313792`](https://github.com/NixOS/nixpkgs/pull/313792):
  `haskell.packages.ghcjs.exceptions` referred to missing package.
- [`PR#314092`](https://github.com/NixOS/nixpkgs/pull/314092):
  `nextcloud-notify_push.tests` referred to missing package.
- [`PR#314109`](https://github.com/NixOS/nixpkgs/pull/314109):
  `githooks.tests` used invalid parameter to `testers.testVersion` helper.
- [`PR#314196`](https://github.com/NixOS/nixpkgs/pull/314196):
  `nixVersions.git.tests` used invalid attribute name when defined tests.
- [`PR#317956`](https://github.com/NixOS/nixpkgs/pull/317956):
  `lix.tests` failed to evaluate as it tried to use non-existent
  attribute.
- [`PR#319518`](https://github.com/NixOS/nixpkgs/pull/319518):
  `ollama.tests` used incorrect construct to merge attributes.
- [`PR#325111`](https://github.com/NixOS/nixpkgs/pull/325111):
  `nextcloud-notify_push.tests` referred already deleted attribute.
- [`PR#329253`](https://github.com/NixOS/nixpkgs/pull/329253):
  `autoprefixer.tests` refers to renamed attribute.
- [`PR#329490`](https://github.com/NixOS/nixpkgs/pull/329490):
  `pypy27Packages.corner.nativeBuildInputs` refers non-existent attribute.
- [`PR#329505`](https://github.com/NixOS/nixpkgs/pull/329505):
  `pypy27Packages.ray.optional-dependencies` refers to non-existent
  attribute.
- [`PR#329511`](https://github.com/NixOS/nixpkgs/pull/329511):
  `python3Packages.pytorch-bin.tests` passes non-existent parameters.
- [`PR#329512`](https://github.com/NixOS/nixpkgs/pull/329512):
  `pypy27Packages.pyreqwest-impersonate` defines non-optional attributes
  as optional.
- [`PR#329515`](https://github.com/NixOS/nixpkgs/pull/329515):
  `varnish60Packages.modules` used invalid `hash` format.
- [`PR#331682`](https://github.com/NixOS/nixpkgs/pull/331682):
  `nixosTests.bittorrent` used an alias in package inputs.
- [`PR#332822`](https://github.com/NixOS/nixpkgs/pull/332822):
  `octave.buildEnv` called the function with undefined attribute.
- [`PR#337406`](https://github.com/NixOS/nixpkgs/pull/337406):
  `apacheKafka.tests` referred to a broken attribute.
- [`PR#337728`](https://github.com/NixOS/nixpkgs/pull/337728):
  `tectonic.tests` referred to a non-existent attribute.
- [`PR#338559`](https://github.com/NixOS/nixpkgs/pull/338559):
  `pypy27Packages.incremental` constructs incorrect derivation with an
  associative array field.
- [`PR#338596`](https://github.com/NixOS/nixpkgs/pull/338596):
  `pypy2Packages.python-engineio-v3` constructs incorrect derivation with an
  associative array field.
- [`PR#338597`](https://github.com/NixOS/nixpkgs/pull/338597):
  `pypy2Packages.python-socketio-v4` constructs incorrect derivation with an
  associative array field.
- [`PR#341497`](https://github.com/NixOS/nixpkgs/pull/341497):
  `dotnet/build-dotnet-module` fails to handle missing `pname`.
- [`PR#341985`](https://github.com/NixOS/nixpkgs/pull/341985):
  `perlInterpreters.perl536` requires already deleted attribute.
- [`PR#346336`](https://github.com/NixOS/nixpkgs/pull/346336):
  `libtorrent` and `rtorrent` `updaterScript` passed non-existent
  parameters.
- [`PR#346689`](https://github.com/NixOS/nixpkgs/pull/346689):
  `nix-plugin-pijul.tests` fix the invalid attribute reference.
- [`PR#346746`](https://github.com/NixOS/nixpkgs/pull/346746):
  `python3Packages.sshfs.optional-dependencies.pkcs11` fix incorrect
  attribute name.
- [`PR#347172`](https://github.com/NixOS/nixpkgs/pull/347172):
  `python3Packages.sshfs.optional-dependencies.pyopenssl`: fix incorrect
  attribute name.
- [`PR#347439`](https://github.com/NixOS/nixpkgs/pull/347439):
  `python3Packages.ifcopenshell.tests` did not pass enough parameters.
- [`PR#348104`](https://github.com/NixOS/nixpkgs/pull/348104):
  `faiss.passthru` attributes were dropped without removing references
  to it.
- [`PR#352825`](https://github.com/NixOS/nixpkgs/pull/352825):
  `pyamlboot.tests` passed the parameter if incorrect type.
- [`PR#355051`](https://github.com/NixOS/nixpkgs/pull/355051):
  `pypy3Packages.home-assistant-chip-clusters` dereferenced `null`.
- [`PR#361669`](https://github.com/NixOS/nixpkgs/pull/361669):
  `kubernetes-kcp.tests` was not passing a required parameter.
- [`PR#367950`](https://github.com/NixOS/nixpkgs/pull/367950):
  `darktable` update script was called with incorrect parameters.
- [`PR#368853`](https://github.com/NixOS/nixpkgs/pull/368853):
  `haskell.packages.ghc865Binary.exceptions` uses invalid attribute name.
- [`PR#368899`](https://github.com/NixOS/nixpkgs/pull/368899):
  `haskell.packages.ghcjs.exceptions` uses invalid attribute name.
- [`PR#372859`](https://github.com/NixOS/nixpkgs/pull/372859):
  `pre-commit.tests` was not updated to use `gitMinimal` attribute.
- [`PR#374899`](https://github.com/NixOS/nixpkgs/pull/374899):
  `redict.tests` definition uses non-existent test reference.
- [`PR#377693`](https://github.com/NixOS/nixpkgs/pull/377693):
  `python3Packages.langchain-ollama` used non-existent attribute names.
- [`PR#384282`](https://github.com/NixOS/nixpkgs/pull/384282):
  `matrix-synapse.tools` referred to already deleted attribute.
- [`PR#385653`](https://github.com/NixOS/nixpkgs/pull/385653):
  `lego.tests` refers to non-existent test.
- [`PR#389369`](https://github.com/NixOS/nixpkgs/pull/389369):
  `nixosTests.floorp` referred to unavailable attribute
- [`PR#397002`](https://github.com/NixOS/nixpkgs/pull/397002):
  `apacheKafka.tests` referred to wrong attribute
- [`PR#399997`](https://github.com/NixOS/nixpkgs/pull/399997):
  `python3Packages.ray` built infinite recursion
- [`PR#400179`](https://github.com/NixOS/nixpkgs/pull/400179):
  `zed-editor.tests` refers to non-existent attribute.
- [`PR#400739`](https://github.com/NixOS/nixpkgs/pull/400739):
  `darwin.moltenvk` dereferences `null` on some targets.
- [`PR#406668`](https://github.com/NixOS/nixpkgs/pull/406668):
  `cudaPackages_11_0.autoAddCudaCompatRunpath.libcudaPath` dereferences
  `null`.
- [`PR#411823`](https://github.com/NixOS/nixpkgs/pull/411823):
  `lauti.tests` refers to non-existent `nixosTests.lauti` test.
- [`PR#412479`](https://github.com/NixOS/nixpkgs/pull/412479):
  `discourse.discourseAllPlugins.tests` refers missing `lib` attribute.
- [`PR#412881`](https://github.com/NixOS/nixpkgs/pull/412881):
  `pythonInterpreters.pypy310_prebuilt` deferred to non-existent attribute.
- [`PR#414769`](https://github.com/NixOS/nixpkgs/pull/414769):
  `minimal-bootstrap` was using incomplete `fetchurl`.
- [`PR#418248`](https://github.com/NixOS/nixpkgs/pull/418248):
  `servarr-ffmpeg.tests`relied on fields missing in `metadata`.
- [`PR#418334`](https://github.com/NixOS/nixpkgs/pull/418334):
  `actual-server.webUi` referred to a deleted attribute.
- [`PR#422612`](https://github.com/NixOS/nixpkgs/pull/422612):
  `cassandra.tests` referred to non-existent attribute.
- [`PR#429767`](https://github.com/NixOS/nixpkgs/pull/429767):
  `haskell.packages.ghc865Binary.exceptions` referred to a non-existent
  attribute.
- [`PR#430449`](https://github.com/NixOS/nixpkgs/pull/430449):
  `steamPackages.steam-fhsenv-without-steam` is an alias to deleted
  attribute.
- [`PR#431112`](https://github.com/NixOS/nixpkgs/pull/431112):
  `fetchurl` did not handle `mirror://` prefix in URLs.
- [`PR#435400`](https://github.com/NixOS/nixpkgs/pull/435400):
  `bluesky-pds.tests` referred to outdated attribute name.
- [`PR#441567`](https://github.com/NixOS/nixpkgs/pull/441567):
  `haskell.packages.ghc902Binary.apply-refact` referred to already deleted
  attribute.
- [`PR#450935`](https://github.com/NixOS/nixpkgs/pull/450935):
  `defaultPkgConfigPackages.libsystemd.tests` referred to already deleted
  attribute.
- [`PR#451620`](https://github.com/NixOS/nixpkgs/pull/451620): misspelled
  the test name.
- [`PR#455308`](https://github.com/NixOS/nixpkgs/pull/455308): reference
  to already deleted file.
- [`PR#455367`](https://github.com/NixOS/nixpkgs/pull/455367):
  `updateScript` calls non-existent function.
- [`PR#456385`](https://github.com/NixOS/nixpkgs/pull/456385): `libcxxStdenv`
  is incorrectly spelled as `libxccStdenv`.
- [`PR#459585`](https://github.com/NixOS/nixpkgs/pull/459585):
  `h2o.tests` required missing `lib` parameter.
- [`PR#460017`](https://github.com/NixOS/nixpkgs/pull/460017):
  `haskell.packages.ghc912.extensions` defers to a deleted package.
- [`PR#463387`](https://github.com/NixOS/nixpkgs/pull/463387):
  `python3Packages.msgspec.optional-dependencies` used invalid type for
  `pythonOlder` argument.
- [`PR#464482`](https://github.com/NixOS/nixpkgs/pull/464482): `vte.tests`
  override already removed flag.
- [`PR#466522`](https://github.com/NixOS/nixpkgs/pull/466522):
  `haskellPackages.3d-graphics-example`: fix attribute name.
- [`PR#473427`](https://github.com/NixOS/nixpkgs/pull/473427):
  `python314Packages.ray.src` defines invalid `sha256` attribute type.
- [`PR#473831`](https://github.com/NixOS/nixpkgs/pull/473831):
  `aws-cdk-cli.tests` used incorrect attribute name.
- [`PR#474199`](https://github.com/NixOS/nixpkgs/pull/474199):
  `pkgsLLVM.git-doc` used invalid `gitFull.doc` nonexistent attribute.
- [`PR#475144`](https://github.com/NixOS/nixpkgs/pull/475144):
  mix of `++` and `+` in attempt to concatenate lists.
- [`PR#478016`](https://github.com/NixOS/nixpkgs/pull/478016): fix typo in
  attribute name.
- [`PR#479832`](https://github.com/NixOS/nixpkgs/pull/479832):
  `llm.tests` referred to non-existent attributes.
- [`PR#480960`](https://github.com/NixOS/nixpkgs/pull/480960):
  `python3Packages.raylib-python-cffi.tests` was missing an `src` input.
- [`PR#483299`](https://github.com/NixOS/nixpkgs/pull/483299):
  `lib.hasFile` used non-existent `builtins.hasFile`.
- [`PR#492601`](https://github.com/NixOS/nixpkgs/pull/492601):
  `sile.tests` referred to invalid attributes after a rename.
- [`PR#495004`](https://github.com/NixOS/nixpkgs/pull/495004):
  `dart-source.fetchGitHashesScript` was deleted by accident.
- [`PR#495980`](https://github.com/NixOS/nixpkgs/pull/495980):
  `libweaver.updateScript` passes non-existent parameter.
- [`PR#496827`](https://github.com/NixOS/nixpkgs/pull/496827):
  `pypy3Packages.zarr.optional-dependencies`: dereferences `null`.
- [`PR#503616`](https://github.com/NixOS/nixpkgs/pull/503616):
  `xdg-desktop-portal.tests` referred to a stale path.
- [`PR#503961`](https://github.com/NixOS/nixpkgs/pull/503961):
  `coqPackages_9_1.verified-extraction` uses undefined variable.
- [`PR#517810`](https://github.com/NixOS/nixpkgs/pull/517810):
  `nim.nim.nimTarget` uses non-existent variable.
- [`PR#523603`](https://github.com/NixOS/nixpkgs/pull/523603):
  `quickwit.tests` referred already deleted test.
- [`PR#524121`](https://github.com/NixOS/nixpkgs/pull/524121):
  `tfenv.tests` used invalid attribute as a package.
- [`PR#525354`](https://github.com/NixOS/nixpkgs/pull/525354):
  `pypy3Packages.adb-shell` refers to an incorrect `passthru` slot.
- [`PR#526836`](https://github.com/NixOS/nixpkgs/pull/526836):
  `bats.tests` referred to a removed `python27` argument.
- [`PR#541102`](https://github.com/NixOS/nixpkgs/pull/541102):
  `flytectl.tests` refers to an invalid `version` attribute.
- [`PR#547466`](https://github.com/NixOS/nixpkgs/pull/547466):
  `coqPackages_8_15.aac-tactics` was referring wrong tag.
- [`PR#565323`](https://github.com/NixOS/nixpkgs/pull/565323):
  `swift.swiftArch`, `swift.swiftOs` use invalid wanr wrapper.
- [`PR#572354`](https://github.com/NixOS/nixpkgs/pull/572354):
  `python3Packages.tomlkit.tests` uses invalid override.
- [`PR#574962`](https://github.com/NixOS/nixpkgs/pull/574962):
  `minio-client.tests` refers to already deleted packages.
- [`PR#577007`](https://github.com/NixOS/nixpkgs/pull/577007):
  `multipath-tools.tests` refers to a deleted test.
- [`PR#577511`](https://github.com/NixOS/nixpkgs/pull/577511):
  `openiscsi.tests` refers to a deleted test.
- [`PR#579394`](https://github.com/NixOS/nixpkgs/pull/579394):
  `beekeeper-studio` refers to deleted `systemd-nspawn-configfile`.
- [`PR#580685`](https://github.com/NixOS/nixpkgs/pull/580685):
  `libmodsecurity.tests` refers to a renamed attribute.
- [`PR#580695`](https://github.com/NixOS/nixpkgs/pull/580695):
  `mailcap.tests` refers to a renamed attribute.
- [`PR#581527`](https://github.com/NixOS/nixpkgs/pull/581527):
  `nginxModules.lua` refers to a renamed attribute.
- [`PR#603966`](https://github.com/NixOS/nixpkgs/pull/603966):
  `coq.rocqPackages.metalib` referred to `src` string as an attribute
  set.
- [`PR#603970`](https://github.com/NixOS/nixpkgs/pull/603970):
  `coq.rocqPackages.serapi.src` referred to a nonexistent attribute
  entry.
- [`PR#603974`](https://github.com/NixOS/nixpkgs/pull/603974):
  `coq.rocqPackages.vcfloat` referred to `src` string as an attribute
  set.
- [`PR#603985`](https://github.com/NixOS/nixpkgs/pull/603985):
  `hercules-ci-agent` constructed test with a missing `fsType`
  filesystem type.
- [`PR#604591`](https://github.com/NixOS/nixpkgs/pull/604591):
  `python3Packages.msgspec` referred incorrectly to `passthru`
  attributes.
- [`PR#604600`](https://github.com/NixOS/nixpkgs/pull/604600):
  `python3Packages.sshfs` deferred to deleted attribute.
- [`PR#604790`](https://github.com/NixOS/nixpkgs/pull/604790):
  `pypy3Packages.tkinter-gl` relied on `tkinter` that does not exist on
  `pypy3`.
- [`PR#604797`](https://github.com/NixOS/nixpkgs/pull/604797):
  `shishi.tests` refers to the unavailable `sharedLibrary` attribute.

Note: It's not the full list of required fixes. For more complex cases I
filed a few bugs to get maintainers' help:

- [`Issue#277285`](https://github.com/NixOS/nixpkgs/issues/277285):
  `pkgsStatic.php` enters infinite loop and exhausts all available
  memory.
- [`Issue#277628`](https://github.com/NixOS/nixpkgs/issues/277628):
  `godot3-mono.nugetSource.meta` detects infinite recursion on
  evaluation.
- [`Issue#277698`](https://github.com/NixOS/nixpkgs/issues/277698):
  `ocamlPackages.janeStreet_0_15` has unsatisfied attributes.
- [`Issue#280377`](https://github.com/NixOS/nixpkgs/issues/280377):
  `tests.cuda` has an unsatisfied `backendStdenv` attribute.

## Did I get the list package for `autoconf`?

Sort of: I managed to write the hack to get a list of packages using
`autoconf` in a few layers deep below top level. It is good enough for
testing close to exhaustive.

But I did not get exhaustive at all. There are two main problems still:

1. The attribute sets are infinite in `nixpkgs`. An example a bit silly
   but still valid attribute is:

   ```
   nix-repl> pkgs.pkgs.pkgs.pkgsCross.riscv64.pkgsMusl.pkgsCross.riscv64.pythonPackages.pythonPackages.pythonPackages.ninja
   «derivation /nix/store/4vnprl12q706s3ilb1g1c2v4bf9pjpc9-ninja-1.11.1.drv»`
   ```

   `nix` the language does not provide the mechanism to compare
   references to shortcut things like `pythonPackages.pythonPackages`
   And each scope has those self-referential package structures.

2. Even if the attribute set was finite in `<nixpkgs>` the mere act of
   listing them takes `100s` of `GB`. It looks like it's because `nix` does
   not collect already evaluated garbage expressions that still have
   references from other parts of the tree. The packages loops in
   `nixpkgs` from `[1.]` do not help in that at all.

I am still hopeful that I can get something decent soon. I can
workaround `[2.]` `RAM` exhaustion by declaring defeat on a single
`.nix` script and run it in incremental mode. Say, to process 100
packages at a time to avoid infinite memory growth.

Another option would be to write a separate tool using `nix` as a
library to parse and evaluate `.nix` code that does this job
specifically. But I'd prefer to try to fix `nix` `GC` behavior first. I
think it's tractable.

## Parting words

Traversing package attribute set in `nixpkgs` is surprisingly
challenging. I think it is fixable and should be fixed (at least for
non-`pkgsCross.*` part of the tree). Fetching metadata about the
packages is a frequent operation for many types of tree-wide changes.

I had a lot of fun writing debuggable `.nix` code to list available
`nixpkgs` attributes. So far my result is hiding at
<https://github.com/trofi/nixpkgs-overlays/blob/main/lib/all-attrs.nix>.

So far I managed to get to 4 levels of attribute depth using `60GB` of
`RAM`. This uncovered at least 27 bugs.

Some of the bugs are very scary:

- `cargo` did not have tests: <https://github.com/NixOS/nixpkgs/pull/277402>
- `lua-wrapper` did not expose correct paths: <https://github.com/NixOS/nixpkgs/pull/277408>

`builtins.tryEval` does not catch all the failure types in attribute
evaluation: `throw` / `assert` are fine, but reference to non-existent
attribute (or `assert`) are not.

`pkgs.nixosTests` attribute set is very slow and RAM hungry to evaluate:
<https://github.com/NixOS/nix/issues/9671>

You can also fix a few `nixpkgs` bugs! Just run `all-attrs.nix` as:

```
$ nix-instantiate --eval --strict ./all-attrs.nix \
    -I nixpkgs=~/path/to/nicpkgs \
    --arg maxDepth 2 --arg verbose 3 --arg ignoreDrvAttrs false
```

And see what you get.

Next steps I'd like to take at some future point:

- batch package listing and package instantiation in smaller batches to
  get RAM usage down to a few `GBs`.
- explore `nix` and garbage collection mechanisms to make it friendlier
  to large evaluations like `all-attrs.nix`

Have fun!
