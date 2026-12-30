# Roadmap of dat

Each step is useful by itself. [DESIGN.md](DESIGN.md) explains the terms and
[VISION.md](VISION.md) the destination.

## 1. Safe storage (done)

- [x] store results by hash in the store of [fortsched](https://github.com/lazy-fortran/fortsched), so that
      two runs with equal file names are both kept
- [x] make `dat push` and `dat pull` fail if any file was not copied
- [x] start a new entry in the laboratory notebook eLabFTW for each new run
- [x] make eLabFTW optional
- [x] write dat completely in Fortran

Two runs that both write `out.nc` can be restored completely.

## 2. Recorded runs

- [ ] `dat run` with declared inputs and outputs
- [ ] run records in `.dat/runs/`, also for failed runs
- [ ] file restriction and network off through the [system interface](https://github.com/lazy-fortran/fortstd/blob/main/SYSTEM.md), first with Landlock on
      Linux. On macOS dat records the run and reports that files are not restricted
- [ ] `dat trace <file>`: the run, code and inputs behind a file
- [ ] `dat repeat <run>`: compare identical or within a tolerance
- [ ] measure on builds, tests and simulations of ours how many runs give equal bytes again, and what prevents it. Copying less by [recipes](MODEL.md#confirmed-by-its-recipe) pays only for these

Done when a test program cannot read an undeclared file by any path, including links,
open file descriptors and child processes.

## Trial

One real run of the orbit code [SIMPLE](https://github.com/itpplasma/SIMPLE) must
show:

1. One command records everything needed.
2. A second machine reproduces the result within a stated tolerance.
3. An AI agent can change and repeat the run, and cannot read another project or
   a password.

The third point uses an early version of the agent rules from step 5. The later
steps begin only if all three hold and dat takes less work than copying files and
writing notes by hand.

## 3. Live results

- [ ] graph of runs from their records, current and stale results, `dat status`
- [ ] reuse of results from confined runs, early stop at equal output
- [ ] `dat watch`: compute stale results in the background, with time limit and budget
- [ ] classes interactive, normal, background, with a pool shared with fo
      ([fortsched](https://github.com/lazy-fortran/fortsched))
- [ ] background work without a trigger: check hashes, repeat old runs

Done when an edit makes exactly the affected results stale, and background work does not
measurably slow interactive work.

## 4. Places and caches

- [ ] named places: scratch, cache, store, archive ([#1](https://github.com/lazy-fortran/dat/issues/1))
- [ ] automatic removal of cached copies that have a verified kept copy
- [ ] `dat mount` shows scratch and kept folders through FUSE on Linux, without administrator rights. Scratch can stand in for a `tmpfs` on `/tmp`:
      in RAM up to a limit, then encrypted on the SSD with a key that ends with the mount. Test: with a limit of 1 GB, writing 20 GB keeps the
      process below 1.5 GB of memory, and all bytes are read back. It replaces `tmpfs` only if a build is not slower in it
- [ ] Slurm jobs, with the restriction on every MPI rank
- [ ] packing of small files for tape and network
- [ ] fetch in advance for the next runs
- [ ] description of places and links with measured latency, bandwidth, price and failure rate (`dat probe`), in fortsched
- [ ] choice of source and place by [cost](MODEL.md#4-cost), with `dat where` for the reason
- [ ] proposal to keep, recompute or copy by the [cost of storage, use and loss](MODEL.md#6-keep-recompute-protect)

Done when a full cache can be deleted at any time without losing a result, a run continues with another copy after its
source is switched off, and estimated times agree with measured ones within a factor of two.

## 5. People and agents

- [ ] policy file, groups from the existing login, `dat check`
- [ ] labels that results inherit
- [ ] agent sessions with a proxy for passwords and named sites

Done when automated attack tests cannot read an undeclared file, reach another
site or obtain a key.

## 6. Exchange and long-term operation

- [ ] pieces of large files, comparison and copy of stores by hash
- [ ] second site and archive following the rule 3-2-1-1-0
- [ ] RO-Crate export for publications: the result with its inputs, code version and origin as ordinary files that need no dat
- [ ] `dat publish <run> --to zenodo`: checks licence, authors and labels, then makes a draft. A person publishes it, since a published record stays. The DOI is noted
      with the run, and `dat pull <DOI>` fetches and checks it again
- [ ] large files in git repositories: git keeps a short text with the hash, dat the content, so that one commit fixes code and data
- [ ] list of results that are cheaper to recompute than to keep
- [ ] storage periods, quotas, encrypted archives, list of all copies, test restores

## One store

- [ ] [fortstore](https://github.com/lazy-fortran/fortstore), the store of FortOS, moves into this repository with its history and becomes the folder `store`. It stays usable by itself, without the rest of dat
- [ ] a store in files beside the one on a bare disk
- [ ] compression as one more kind of record. Stores that exist stay readable
- [ ] cutting of large files into pieces in machine language, since it limits saving to about 120 MB/s
- [ ] the commands of dat use this store. Runs in the store of fortsched are copied once, then that way is removed
- [ ] [fortsched](https://github.com/lazy-fortran/fortsched) keeps tasks, dependencies and file watching and gives up its own store. It asks for values and names through the four operations, and the program that uses fortsched supplies the store. dat uses fortsched, so fortsched must not depend on dat
- [ ] [fo](https://github.com/lazy-fortran/fo) supplies this store to fortsched. Results of builds then carry their cost, are shared between machines and leave a full disk first
- [ ] MCP server over the same functions as the command, through [fortmcp](https://github.com/lazy-fortran/fortmcp)
- [ ] results of [fortcache](https://github.com/lazy-fortran/fortcache) lie in this store, only its key of a compiler call stays there

Done when a stick of FortOS and a folder on Linux are read and written by the same `dat`, and a build of fo on one is reused on the other.

## Several machines

Their steps are in [SCALE.md](SCALE.md#order).

## Later decisions

- dropping reproducible results without asking
- saved state of running programs with CRIU
- FortOS as a place to run a job, once it can start a program built by its own
  compiler
