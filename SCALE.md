# From USB stick to data center

One program and one [format](https://github.com/lazy-fortran/fortstor/blob/main/FORMAT.md) serve a stick, a laptop, a team and a data center. [MODEL.md](MODEL.md) gives the common model of places, cost and failure,
[DESIGN.md](DESIGN.md) the steps on one machine. This document adds several machines, several writers and rights. State: designed, not built.

## Core

**What never changes is a value, named by its hash. What changes is a name.** Four operations suffice:

```text
put(bytes)                   -> hash
get(hash, range)             -> bytes
read(name)                   -> hash
commit(names: old -> new)       all together, or none if one of them has changed meanwhile
```

| Known as | Is |
|---|---|
| folder, table, index, bucket | a value that lists other values |
| version, snapshot, branch, history | one more name |
| transaction | one `commit` |
| duplicate | the same hash |
| damage | content that does not fit its hash |
| cache, copy, backup, archive | the same value at another place |
| origin | a value that lists inputs, program and cost |
| garbage | what no name leads to |

A place offers four operations as well: add if absent, read, list, remove. A bare disk gets them from a thin layer.
Rights, encryption, cost and redundancy say who may use a value and where it lies. They change neither values nor names.
A feature that needs a fifth operation is redesigned.

## Setups

| Setup | Runs | Order of changes |
|---|---|---|
| program, stick, laptop | the library inside the program | a lock on the machine |
| second copy on another disk or PC | the same command on both sides | at the first place, the second one fetches |
| team with object storage | the same command, no server of its own | conditional write of the storage |
| three or more machines | `dat serve` on each, all with the same tasks | majority of three or five machines |
| several buildings | as before, with places in groups | home of each domain in one group, copies in the others |

Moving to the next setup copies packs and changes nothing in them.

## Parts

| Part | Property | Coordination |
|---|---|---|
| pack: many values, sealed | never changes, named by its hash | none. Any copy is as good as another and is checked by its hash |
| index file | never changes, can be computed again from packs | none |
| log of a domain: changes of names | grows by numbered entries | the only part that needs an order |
| cache in memory and on SSD | can be erased at any time | none |

A *domain* is a project, a person or a job with a key of its own. Domains do not wait for each other, so throughput grows with their number. A transaction covers one domain.

### Order without a server

In object storage, change `N` of a domain is an object with the number `N` in its name, written with the condition that no object of this name exists.
Of several writers [the first one to finish succeeds](https://docs.aws.amazon.com/AmazonS3/latest/userguide/conditional-writes.html), the others get an error.

```text
1. write packs with the new values
2. write change N + 1 with If-None-Match: *
3. on error 412: read the new changes, check whether they touch the same names, repeat 2 or report a conflict
```

A machine that stops between 1 and 2 leaves packs to which nothing leads. Cleaning removes them after a period longer than any upload.
A commit costs at least one round trip to the storage. Many small changes therefore share one commit.

A repeated attempt must not count twice. A writer therefore puts a name of its own with the number of its last piece of work into the same change. After a crash it reads this number and
continues behind it.

### Order on own machines

For short waiting times the same log lies on three or five machines. The algorithm is [Raft](https://raft.github.io/raft.pdf), the only one of its kind in the system: one elected leader,
and a change is confirmed when Raft has it on the disks of a majority. One or two machines may then fail. The format stays the same.
The [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md#failure-and-failover) says what happens at each failure.

## Tables

[Delta Lake](https://github.com/delta-io/delta/blob/master/PROTOCOL.md) solves the same task for tables in object storage: Parquet files that never change, and a log of numbered commits that nobody overwrites.

| Delta Lake | dat |
|---|---|
| numbered log, state by replay from a checkpoint | the same, with one kind of start record instead of several kinds of checkpoints |
| progress of a writer in the same commit | taken over, see above |
| lists of deleted rows instead of new data files | taken over for changes of single rows in columns |
| smallest and largest value of each column per file, in the log | taken over, in the map of the table, so that a question reads only pieces that can match |
| old files stay for a time, 7 days by default, so that running questions end | taken over for cleaning with several machines |
| a table names the features that a reader or writer must know | taken over for every domain |
| one log per table | one log per domain, so files and several tables change together |

A table in dat is a map to Parquet pieces and recent rows. `dat` offers it as a Delta table: it writes a Delta log that leads to the same Parquet files, so other programs read it without a conversion.
The files are then readable for whoever may read this place, since these programs do not know the seal of dat. Only a person with the right to pass on data switches this on.

## Lessons from git

| git | dat |
|---|---|
| content named by its hash, folders as lists of hashes, each commit with the hash of the one before | the same |
| a branch is a name | the same |
| `fetch` sends what the other side lacks | taken over for copies between places |
| `reflog` brings back what a wrong command removed | the last state of each hour and each day keeps a name |
| works without a network, each copy is complete | taken over, but a copy may hold a part |
| unused objects stay for a time | taken over |
| joins two versions of a text line by line | stays with git. For other data dat reports a conflict and never joins silently |
| large files, rights for a part and partial copies came late | part of the first design |

## Places below

| Place | Used as | Counts as |
|---|---|---|
| file, folder, disk | the bare format or files | one place, its group is the machine |
| S3 storage of a provider | packs, log with conditional writes | one place with the redundancy that the provider states |
| Ceph through its S3 gateway | the same | one place for the whole cluster, since Ceph makes copies itself |
| Ceph RBD, LVM or another block device | a bare disk | one place |
| tape, cold storage | packs only, never the log | one place with a long waiting time |

The [documentation](https://docs.ceph.com/en/squid/radosgw/s3/objectops/) of the gateway of Ceph names conditions for reading only. Whether it also refuses the second of two writers reliably
is tested before a log is put there. Until then it takes packs, and the log lies elsewhere.

`dat probe` measures waiting time and throughput for reading and writing at each place, with small and large requests, and repeats this in operation. The [cost](MODEL.md#4-cost) uses these numbers
to choose where a pack is read, how large a request is, what is fetched in advance and what moves down. A place that becomes slow or fails is seen by the same numbers.

A copy that lags behind sends what its limit allows, oldest first, and raises an alarm. It never stops completely because too much is waiting.

## Consistency

| Choice | Reader sees | Cost |
|---|---|---|
| `current` | all changes confirmed before the question | a question to the log |
| `known` | a complete earlier state, with its age | none, also works without a network |
| fixed state | always the same | none |

Every state is complete: files, rows and indices of one change appear together. If the network splits, the side with the majority goes on writing and the other one reads `known`.
A domain can allow the other side to write a branch, a second name, until a rule or a person joins both.

## Rules of a domain

A domain has one short list of rules. A new domain has the rules of `work`, so nobody has to write any. The names are the classes of storage that S3 shows.

| Rule | `scratch` | `work` | `keep` | `personal`, an example |
|---|---|---|---|---|
| copies | 1 | 2 on different machines | 3 in two buildings, one that nobody can delete | as `keep` |
| location | any | any | any | only in the EU |
| earlier states | none | hours, days, months | all | 90 days |
| storage period | until the room is needed | until a person deletes | at least 10 years | at most 3 years, then erased |
| second place behind by at most | | 1 day | 1 hour | 1 hour |
| speed | what is left | normal | normal | normal |
| trace | changes | changes | changes and reading | changes and reading |

- **Places describe themselves.** Machine, building, country, owner, and whether they can refuse deletion are facts about a place. A rule names what is required, and dat chooses the places.
- **Speed** is a guaranteed share and an upper limit for each domain, plus an optional largest waiting time. Repair, copying and cleaning take what is left, but never less than the rule on copies needs.
- **Backup is no separate product.** It is a place off site with other login data that may add and not delete. dat reads a sample back every week, and every three months it restores a whole domain and compares the hashes.
- **Erasing** what never changes: a person or a case that may have to be erased gets a domain of its own. Its key is destroyed at all places, which makes every copy unreadable, also the ones that refuse deletion.
- **Hold.** A right of its own stops every deletion and erasure in a domain until it is lifted. If two rules contradict each other, dat refuses them when they are set, not years later.

Rules are enforced where they cannot be avoided:

| Rule | Enforced by |
|---|---|
| who can read | the key. Without it the bytes are useless, at every place |
| who can change names | the log, which takes only signed changes of holders of the right |
| no deletion before the period ends | the place, by its own lock on deletion. dat shows a rule as fulfilled only if the place confirms this |
| location, copies | dat sends no pack to a place that does not fit, and counts what is really there |
| trace | the log. Each entry contains the hash of the one before, and a second place holds the newest hash, so removing an entry is noticed |

`dat check` compares rules with facts and lists what is broken. The report with the log is the evidence for an audit. dat supplies the means for laws and standards, and the certificate is given to an organisation, not to a program.

## Redundancy

Copies, parity or a recipe follow from the [rules of the domain](#rules-of-a-domain) and the [cost](MODEL.md#5-failure-and-redundancy).
Every machine compares its packs with the list, reads all of them again within a set period, and fetches or computes what is missing or damaged. Several machines repair at once, as the packs of one lie spread over all others.

## Rights

| Task | Solution |
|---|---|
| who | users and groups of the existing login (OpenID Connect), short-lived tokens for programs and agents |
| sharing encrypted data | the key of the domain is sealed once for each member, with the public key of the member. A new member needs one small record and no new copy of the data |
| may do what | read, add, change names, delete, grant. For a domain or a part of its names. What is not allowed is denied |
| where it is checked | by `dat serve`, for every view alike: files, S3, SQL, search, MCP. Without a server by the storage and by who has the key |
| protection from the storage provider | packs are sealed before they leave the machine |
| withdrawal | tokens end at once, new packs get a new key. What somebody has already read cannot be taken back |
| trace | who read or changed what and when, and from which data and program it was made ([origin](MODEL.md#11-origin-and-limits)), in a log that its users cannot change |
| deletion | only a holder of this right, after a period in which it can be undone. A second copy can refuse deletion altogether |

Equal values are stored once within a domain only. Otherwise the size of an upload would tell whether another domain has the same file.
A search index has the rights of its sources, so it exists once per domain.

## Limits of size

[Ceph](https://docs.ceph.com/en/squid/start/) needs at least one monitor, one manager and as many storage daemons as copies. Here the following is tested with every change:

| Limit | Value |
|---|---|
| programs to install | 1 |
| kinds of servers | 1 |
| commands to add a machine | 1 |
| files that must be edited before the start | 0 |
| running processes on one machine without a network | 0 |
| time of the single-machine benchmark after a feature for clusters | not measurably longer |

A feature that breaks one of them is not taken in. A view such as SQL or S3 uses only values, maps and names with transactions, and is a separate module that can be left out.

## Comparison with other systems

A mode is finished when its measurement is published, on the same machines and with the same confirmation of writes, also where dat is slower.

| Mode | Compared with |
|---|---|
| files | btrfs, ext4 and ZFS with encryption, CephFS over a network |
| objects | MinIO |
| columns | DuckDB, ClickHouse, Delta Lake with Spark |
| rows | SQLite, PostgreSQL |
| search, vectors | full text of SQLite, FAISS |
| blocks | LVM, volumes of ZFS |
| all in one | load, change, query, copy and recover the same data, against a chain of the systems above |

Measured are throughput, median and slowest 1 % of the waiting times, memory, and time until all copies exist again after a failure.

## Tests of failure

- power cut at any write, on any machine
- lost, doubled, delayed and reordered messages, split networks, wrong clocks
- full, slow and silently damaged disks
- a machine that comes back with an old state
- all of it in a simulation whose course follows from one number, so that every error can be repeated, and then on real machines
- after each run: no confirmed change is missing, all readers of `current` agree, nobody has read without the right to it

## Order

Each step works by itself and keeps all limits above.

| Step | Result |
|---|---|
| 1 | a store that survives power cuts and damaged start records, with history and compression, in [fortstor](https://github.com/lazy-fortran/fortstor) |
| 2 | encrypted copy off site that cannot be deleted from here, test of its return, `dat check` for copies and age |
| 3 | `dat serve`, as a library to which programs add tasks, addresses and pages of their own. First a [search engine](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md#first-service), then a folder shared by two machines, sharing by keys |
| 4 | three and five machines with Raft, claims, repair, replacement of a version without a stop |
| 5 | records of runs, tasks run where their data are, cost decides what is kept, copied or computed again |
| 6 | tables and SQL, MCP, a cache with the basic commands of Redis |
| 7 | object storage as a place for the log, S3 as a view |
| 8 | login, rights, trace, storage periods, shares of speed |
| 9 | parity, full text and vectors, measurements for operation, review by an outside security firm |

The search engine takes parts of later steps forward: claims from 4, object storage as a place for packs from 7, login and rights from 8. It does not need Raft, since one machine orders its names.

Blocks as a device follow only if a user needs them.
