# dat

dat records where a computed result came from, repeats it, and controls who
and what may read it. It runs on Linux next to git, Slurm and the file systems
already in use.

## Status

| Command | State |
|---|---|
| `dat commit`, `dat push`, `dat list`, `dat pull` | available, described below |
| `dat run`, `dat repeat`, `dat trace`, `dat watch` and access policies | planned |

[PHILOSOPHY.md](PHILOSOPHY.md) has the rules on one page, [VISION.md](VISION.md) shows the destination, [MODEL.md](MODEL.md) the common model for data and computing, [DESIGN.md](DESIGN.md) what is built first,
[ROADMAP.md](ROADMAP.md) the order, [SCALE.md](SCALE.md) the way from one USB stick to a data center.

## Install

dat is written in Fortran and runs on Linux. It needs gfortran, a C compiler for its
libraries, [fpm](https://fpm.fortran-lang.org/) and [rclone](https://rclone.org/).

```sh
git clone https://github.com/lazy-fortran/dat
cd dat
fpm install --profile release       # ~/.local/bin/dat, a directory that must be in PATH
```

## Use

```sh
export DAT_DATA=/data/project       # long-term storage, shared by all runs
dat pull inputs                     # copy DAT_DATA/inputs to this directory
dat commit -m "Scan of the coil current"
./my_program
dat push                            # Stored run 20261224-180000-0f9a1c with 12 files
```

Later, in any directory:

```sh
dat list                            # 20261224-180000-0f9a1c  Scan of the coil current
dat pull 20261224-180000-0f9a1c     # restore it as a new directory of that name
```

- `dat commit -m <message>` describes the run in `metadata.json`: title, status `running`
  and start time. The first line of the message is the title, further lines are the text
  `message`. Programs may add their own fields to `metadata.json`. Those below
  `metadata.extra_fields` also go to the notebook eLabFTW.
- `dat push` stores all files of the current directory as one run and sets its status to
  `finished`. If any file cannot be stored, it reports an error and the run stays
  `running`. Pushing again stores a new run only if a file has changed. Without
  `dat commit`, a new directory gives a run named `Untitled`, a later push keeps the
  previous title.
- `dat pull <run>` restores a run completely and checks every file. It never writes into
  an existing directory.
- `dat pull <path>` copies the directory `DAT_DATA/<path>` into the current directory. A
  file that is already there with different content is an error and stays unchanged.

Every run is kept, also if several runs write files of the same name. A new `dat commit`
after `dat push` starts the next run in the same directory.

## Stored files

dat stores files under the hash of their content, so equal files take space only once.
They are therefore not readable under their names in `DAT_DATA`: use `dat pull <run>`.

- A link to a file is stored as the file itself. A link to a directory is an error.
- Directories named `.dat` are not stored.
- Of the permissions, only "executable" is kept. File times are not kept.
- An rclone remote needs free space for one run in `~/.cache/dat` (or
  `$XDG_CACHE_HOME/dat`) during a transfer. Copies of the run records stay there.
- For a group, make `DAT_DATA` writable for the group with `chmod g+ws` and set
  `umask 002`. Read permission is enough for `dat list` and `dat pull`.

## Configuration

| Variable | Meaning |
|---|---|
| `DAT_DATA` | long-term storage, an existing directory or an rclone remote such as `nextcloud:data`. Default `/proj/plasma` |
| `ELAB_URL`, `ELAB_KEY` | optional: address and key of an [eLabFTW](https://www.elabftw.net/) laboratory notebook. If both are set, each run gets an experiment there. Needs curl |

## Service for other programs

A program that depends on dat gets a web service to which it adds its own pages and
tasks. [`example/`](example) is a small one with a login and live numbers.

```fortran
type(service_t), target, save :: service
type(work_t), target, save :: work

call settings_read(settings, 'example.conf', status)
call serve_page(service, 'GET', '/pages/*', show_page, role='reader', in_worker=.true.)
call serve_open(service, 'example', '1.0', settings, status)
...                                                 ! what takes long, such as opening a store
call serve_work(service, work, crawl_some, c_null_ptr, status, threads=4, share=0.5)
call serve_run(service, status)                     ! until systemd, launchd, Windows or a person stops it

subroutine show_page(visit, exchange)               ! several threads call it
    type(visit_t), intent(inout) :: visit           ! who asks, and the rest of the path
    type(exchange_t), intent(inout) :: exchange     ! request and answer of fortweb

    call exchange%reply(200, 'text/plain', visit%who%name//' reads '//visit%rest)
end subroutine show_page
```

| Module | Contents |
|---|---|
| `dat_serve` | pages, background work, health, events, clean stop |
| `dat_accounts`, `dat_access` | users with roles, invitations, sessions, keys for programs |
| `dat_vault`, `dat_sealed_vault` | where accounts lie: one small interface, and encrypted files behind it |
| `dat_counters` | numbers with their rate, the last 10 minutes and the last day |
| `dat_claims` | a claim on a name for some seconds, with a number that only grows |
| `dat_work` | threads with a share of the time, less of it while answers are late |
| `dat_settings`, `dat_guard` | settings from a file, limits for attempts |

- `/health` answers from the first moment, also while the program starts. `/ready` says
  whether people can be sent there.
- `POST /api/login` with name and password opens a session. The other addresses below
  `/api` are for accounts, keys, invitations, counters and events, and `/api/live` sends
  counters and events as they come.
- A program sends its key as `Authorization: Bearer KEY`.
- The first start writes an invitation for the administrator to `first-invitation` in the
  folder of the setting `data`.
- TLS is left to a proxy on the same computer. Set `proxy = yes` and `origin`, and let the
  proxy pass `Host` and `X-Forwarded-For`.
- Programs need the compiler flag `-frecursive`, since pages run in several threads.

Settings: `address`, `port`, `data`, `key`, `origin`, `https`, `proxy`, `login-path`, `loops`,
`workers`, `connections`, `late-milliseconds`, `longest-claim`, `patience`.

## Related projects

[fo](https://github.com/lazy-fortran/fo) builds and tests Fortran code. dat runs
the finished program and records its inputs and results. Neither needs the other.

MIT license, see [LICENSE](LICENSE).
