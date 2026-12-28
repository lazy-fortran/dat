# Philosophy of dat

**As simple to use as Unix, as safe as git, as fast as a database. From USB stick to data center.**

What never changes is a value, named by its hash. What changes is a name. All data are values and names, and four operations use them ([core](SCALE.md#core)).

## Rules

1. **Nothing is lost by a mistake.** A change makes a new value. The old one stays until its time is over.
2. **What came from outside is kept, what was made inside can be made again.** [Cost](MODEL.md#6-keep-recompute-protect) decides about the second kind, only a person about the first.
3. **One cost rule instead of many special cases.** Place, copies, cache, archive and recomputing follow from size, use, time and risk, with measured numbers.
4. **One log instead of many agreements.** Only the change of names needs an order.
5. **Files and hashes only.** dat knows nothing about servers for code, packages or schedulers. They are places where a file was found.
6. **Safe without a decision.** Encrypted, checked, versioned and denied by default. What weakens it is a choice of a person and visible.
7. **Small stays small.** One program for every size. What a laptop does not need costs it nothing.
8. **Open at any time.** Everything can be copied out as ordinary files and Parquet tables, without dat.
9. **Measured, not claimed.** Speed is compared with the best system for each use, on the same machine and with the same safety, also where dat is slower.
10. **People and agents are equal users.** The same commands, the same rights, the same record.

A feature that breaks a rule is redesigned.

## Taken from Unix

| Unix | dat |
|---|---|
| everything is a file | everything is a value or a name |
| small programs and pipes | commands read and write plain streams |
| text for everyone | output for people, `--json` for programs |
| a directory entry is separate from the content | a name is separate from the value |
| mounted storage appears in the same tree | every place appears as folders |
| replacing a file by `rename` in one step | `commit`, for many names at once |
| overwriting and `rm` destroy | the earlier state stays reachable |
| `fsync` has to be remembered | `commit` returns when the data are safe |
| one user who may do everything | a right for one purpose and a limited time |

[SCALE.md](SCALE.md) has the same for git and Delta Lake.
