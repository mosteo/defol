[![CI](https://img.shields.io/github/actions/workflow/status/mosteo/defol/selftest.yml?label=CI)](https://github.com/mosteo/defol/actions/workflows/selftest.yml)

## Defol

Defol (deduplicate folders) is a command-line tool that helps you find
duplicate files and folders.

It is heavily inspired by [rdfind](https://github.com/pauldreik/rdfind),
producing similar output, and treating the first folder given in the path as
the reference folder. This simplifies locating duplicates outside that tree.

Main characteristics:

- **Intuitive defaults**: Just run `defol` and optionally pass folder paths to
  compare. By default, it excludes empty files and folders with little overlap
  from the report.
- **Fully parallelized**: it uses all available CPU cores for file comparison.
  - Informal tests show speed-ups of up to 3x compared to `rdfind` and `rmlint`
    (with I/O caching), similar speeds for a "cold" filesystem.
- **Lazy loading**: it only reads the files to be compared when necessary.
- **Smart comparison of files**: it uses a combination of file size, content, and
  hash to determine which files are duplicates.
- **Duplicate folder detection**: it can find folders with a high degree of overlap
  in their contents.
- **Safe deletion**: it can delete duplicate files and folders, with a dry-run mode
  to review what would be deleted before actually performing the deletion.
- **Deferred deletion**: by default, deletions are carried out after matching,
  which allows safe interruption in case of second thoughts during matching.
- **Configurable**: it has several options to customize its behavior, including
  exclusion of empty files, minimum folder overlap, and more (see `defol --help`).

## Reference tree

Although `defol` can be used to find duplicates within a single folder, it is
particularly useful when comparing multiple folder trees. The first folder given
in the command line is considered the *"primary"* or *"reference"* tree. Any
duplicate sets will involve one file from the primary tree and one or more files
from the other trees. In case of enabling deletions, the primary tree is always
preserved, and files in other trees are deleted as needed.

This use case is useful when you have a reference folder (e.g., a master copy of
your photos) and want to find duplicates in other folders. This also speeds up
the matching process, as candidates for matching are greatly reduced.

When enabling reverse mode (`--target-primary`), the primary tree is still used
as reference, but files in the primary tree are deleted instead of those
outside. This is useful when you want to find duplicates in the primary tree
and keep those outside, e.g., when you want to clean up a folder from files
found elsewhere.

When a tree is a copy of the primary one, matches in unrelated places are
usually noise, and deleting them would leave folders half empty. Use
`--same-path` to match only files with the same path relative to their roots.
This also speeds up matching. The less strict `--namesake` only requires the
same file name:

```sh
# With keep/a/x, copy/a/x and copy/b/x identical, only copy/a/x is matched
defol --same-path keep copy
```

A folder given more than once will be ignored after the first occurrence. This
simplifies comparing a folder against its siblings:

```sh
# Compare reference_folder against its siblings
defol ./reference_folder ./*
```

If no paths are given, the current working directory is used as the primary (and
only) tree. In this case, duplicates can be found among any two files in this
tree.

## Duplicate File Detection

Duplicates are reported in a single match set, with one of the following
outcomes for each identical file in the set:

- **Starter_In_Primary_Tree**: A file in the primary tree (first path given)
- **Sibling_In_Primary_Tree**: Duplicate in same folder as starter in primary tree
- **Matched_In_Primary_Tree**: Duplicate elsewhere in the primary tree
- **Starter_In_Another_Tree**: A file with duplicates when no copy exists in primary tree
- **Sibling_In_Another_Tree**: Duplicate in same folder as starter outside primary tree
- **Matched_In_Another_Tree**: Duplicate elsewhere outside the primary tree
- **Linked_In_Primary_Tree**, **Linked_In_Another_Tree**: Duplicate whose
  deletion wouldn't free any space (see [Hard links](#hard-links))

With `--mark-older` there may be additional lines for some files, with kind
**Older_In_Primary_Tree** or **Older_In_Another_Tree** (see [Dates](#dates)).

The primary tree is the first folder given in the command line, which
determines the classification of matches. A starter is the first file in the
match set, but it is not a special file, just the first one found in a set of
duplicates. However, it is guaranteed that if a duplicate exists in the primary
tree, the starter will be in the primary tree. As a consequence, in a match set
there cannot exist a starter in the primary tree and another starter in another
tree.

Match sets are deterministic, with files sorted by their match kind and path.

Results are saved to a `defol_report.txt` file in the current working
directory. When there is nothing to report, this file isn't created, and one
from a previous run is left as it was.

Use `--report FILE` to write to another file, whose parent folder must exist.
This file is always overwritten, even if there is nothing to report, and
`defol` ends with an error before comparing anything if it can't be created. If
it is within one of the folders to compare, it is ignored and counted as
skipped.

Use `--no-report` to not write any file. Use `--cleanup` to delete all files
named `defol_report.txt` in the current directory and below. A file given with
`--report` is never deleted.

### Hard Links

Hard links to the same data are matched without reading them. They can be
deleted as any other duplicate, but the data is freed only when no links to it
remain, inside or outside of the given folders. Files marked as `dele` that
don't free anything are reported with one of the `Linked_In_` kinds instead of
the usual ones. If all links to some data would be deleted, one of them is
reported with its usual kind. This way, the sizes of the `dele` files that
aren't linked add up to the space that would be freed.

These figures presume that everything marked as `dele` is deleted.

If the same folder is found through two different paths, for example because of
a bind mount, nothing is deleted in it, as it would disappear from both.

### Dates

Modification dates aren't used to find duplicates nor to choose which ones to
delete. However, if a file to be deleted is older than all its copies to be
kept, its date would be lost, and it may be the original one. The number of
such files, if there are any, is printed at the end.

Use `--mark-older` to find them in the report. Each one has an additional line
after its usual one, with the same columns but `info` instead of `dele`:

```
MATCHED_IN_ANOTHER_TREE dele 12 5000 /copy/photo.jpg
OLDER_IN_ANOTHER_TREE info 12 5000 /copy/photo.jpg
```

Differences of up to two seconds are ignored, as that is the precision of some
file systems.

### Repositories

Files in version control repositories are often found elsewhere, and deleting
only some of them would leave a broken working copy. With `--atomic-repos`,
nothing is deleted in a repository, neither files nor folders, unless all of
its files would be deleted:

```sh
defol --atomic-repos -m 0 --same-path keep copy
```

- A repository is any folder containing `.git`, `.hg` or `.svn`. Only the
  topmost one within the given paths counts, so submodules are part of the
  repository that contains them. One of the given folders can be a repository
  itself. However, a repository isn't detected when given only a path inside
  it, so give the whole repository or a folder above it.
- Use it with `-m 0`. Otherwise empty files are skipped, and the repositories
  that contain any of them, which are most, are never deleted. This can be
  slow with thousands of empty files with the same name, such as
  `__init__.py`, unless `--same-path` is also used.
- Links and special files never match, so repositories with any of them are
  always kept. So are folders that can't be read completely.
- Repositories in which some files would be deleted without this switch are
  listed at the end.
- The report is written, and deletions start, once everything is compared. For
  this reason it can't be combined with `--now`.
- Folders with subfolders are never deleted, so `--delete-dirs` by itself may
  delete only part of a completely duplicated repository. Use `--delete` to
  delete all its files.

## Duplicate Folder Detection

By default, `defol` will also include folders with more than 50% overlap in its
report.

Note that a best effort is made not to double-count in corner cases (a single
folder containing more than one identical file, or nested duplicate folders),
but some oddities may arise in such cases. For folders with unshared root
(e.g., within different trees given in the command line), accounting should be
correct.

File names are considered part of the folder contents. This means that two
folders with identical file contents, but different file names, will have a
very high overlap, but not 100%.

In consequence, a 100% overlap means two folders contain exactly the same files
with the same names.

Links and special files (pipes, devices...) never match anything else, so a
folder that contains any of them can't have a 100% overlap.

The possible outcomes in a match set for folders are:

- **Dir_In_Primary_Tree**: A folder in the primary tree (first path given)
- **Dir_In_Another_Tree**: A folder with some overlap outside the primary tree

## Usage

See `defol --help` for a full list of options and usage information. Note that
`defol` defaults will exclude empty files and folders with little overlap from
the report, which might produce misleading results if unaware. These behaviors
can be changed with command line options.

The progress of the comparison is shown only in a terminal. When the output is
redirected to a file or another program, there is just a line for each
completed phase, besides any warnings and the final report.

Debug output can be enabled by defining the `DEFOL_DEBUG` environment variable,
e.g.: `DEFOL_DEBUG= ../bin/defol`. Slightly less verbose output can be enabled
by defining the `DEFOL_VERBOSE` environment variable.

## What Would Remain

The report lists only duplicates. To decide if a folder is redundant, use these
options, which refer to the trees where deletions would happen:

- `--summary` prints a table with a row per folder, up to `--summary-depth`
  levels (1 by default). Rows include everything below each folder, and the
  ones with more unmatched data go first.
- `--list-unmatched` adds the files that would remain to the report, after the
  matches, with these kinds:
  - **Unmatched_In_Primary_Tree**, **Unmatched_In_Another_Tree**: no identical
    file was found that allows deleting it.
  - **Skipped_In_Primary_Tree**, **Skipped_In_Another_Tree**: it was not
    compared. These are files excluded by `--min-size` (by default, empty
    ones) or `--max-size`, links, special files, and anything unreadable.

```
$ defol --summary photos usb

Summary of TARGET: /home/user/usb
        Total          Matched        Unmatched          Skipped
  size  files      size  files      size  files      size  files  ratio  folder
2.0 GB   2100  512.0 MB    400    1.5 GB   1700       0 B      0    25%  old
5.0 GB   5003    5.0 GB   5000       0 B      0       0 B      3    99%  dcim
7.0 GB   7103    5.5 GB   5400    1.5 GB   1700       0 B      3    78%  TOTAL
```

Everything counted as matched would be deleted, and all the rest would remain.
A last line has the totals in bytes, including the space that would be freed,
which excludes [hard links](#hard-links) to data that would remain.
The ratio is the matched portion of the data, rounded down. It is 100% only if
nothing would remain in the folder, not even skipped files, so anything else is
at most 99%. Links, special files and unreadable folders count as one file
without data.

## Visual Map

With `--map`, `defol` draws a map of the duplicated data once matching ends.
Boxes are folders, with an area proportional to their size:

```
$ defol --map photos

Map of /home/user/photos
+2021----------++=2019=-------++#backup#----+
|............==||=============||############|
|======........||=============||############|
+--------------++-------------++------------+
. unmatched                 150.0 MB     90
    of which skipped             0 B      2
= matched, kept             260.0 MB    131
# matched, to be deleted    190.0 MB     87
  total                     600.0 MB    308
```

- With one folder, the map shows the duplicates within it.
- With two folders, each one takes half of the map, at its own scale. As
  usual, the first one is kept and deletions would happen in the second one.
  Use `-p`/`--target-primary` to reverse this.
- Folders with the same relative path have the same relative place in both
  halves, to ease comparing them. Folders found only in the second one go last,
  at the right or the bottom.

The legend shows the size and number of files in each state, for each folder.
Skipped files are those that were not compared, as described in the previous
section. They are drawn as unmatched, because they would remain. Hard links
that would be deleted without freeing any space are drawn with `%`, or in
yellow.

The names of fully duplicated folders are highlighted: `#name#` when everything
in them would be deleted, `=name=` otherwise. This requires that all files have
a match, so a single link, special file or empty file is enough to prevent it.
A box named `+N` groups N folders that are too small to
be shown separately.

In a terminal, the map uses colors and Unicode characters. When redirected, or
if the `NO_COLOR` environment variable is set, it is plain ASCII. Use
`--map-style ansi` or `--map-style ascii` to force either one.

The width of the map is that of the terminal, or 80 characters when redirected.
Use `--map-width N` to set another one, between 24 and 400, or export the
`COLUMNS` environment variable. The former takes precedence.

Use `--map-style utf8` for Unicode characters without colors or any other
escape sequences, for example to save the map in a file or to paste it
elsewhere. The names of fully duplicated folders are marked as in `█name█`.

Both `ansi` and `utf8` use the same fills: `·` for unmatched files, `░` for
matched files to be kept, `▓` for hard links that don't free any space, and `█`
for files to be deleted.

The map is only for viewing, so it can't be combined with deletion options.

## Deletion of Duplicates

By default, `defol` only reports duplicates without deleting them. The report,
however, contains a column with value 'keep'/'dele' indicating which files
would be deleted by `--delete-files` and `--delete-dirs` options. When one
of those options is used, `defol` will delete all files/folders marked as
'dele' if the safety `--dewit` is used too. Without `--dewit`, `defol` will
just print a summary of what would be deleted.

**Always review the report before using deletion options.** Alternatively, it
is simple to manually delete files by relying on the report contents with a bit
of grepcutting, e.g.:

```sh
# Print all duplicate files outside of the primary tree
cat defol_report.txt | grep MATCHED_IN_ANOTHER | cut -d' ' -f5- | while read file; do ls -l "$file"; done
# Replace ls -l with rm -i to interactively delete files or -f to force deletion
```

File deletions are normally carried out after matching. When `--now` is used on
top of `--dewit`, file deletions enqueued during matching are performed
immediately, while directory deletions are still carried out after matching has
completed. Hence, `--now` also requires `--delete-files` or `--delete`.

If anything can't be deleted, `defol` goes on with the rest, lists the errors
at the end (also with `--quiet`), and its exit code is 1.

## Disclaimer of Warranty

There is no warranty for the program, to the extent permitted by applicable
law. Except when otherwise stated in writing the copyright holders and/or other
parties provide the program "as is" without warranty of any kind, either
expressed or implied, including, but not limited to, the implied warranties of
merchantability and fitness for a particular purpose. The entire risk as to the
quality and performance of the program is with you. Should the program prove
defective, you assume the cost of all necessary servicing, repair or
correction.

## Limitation of Liability

In no event unless required by applicable law or agreed to in writing will any
copyright holder, or any other party who modifies and/or conveys the program as
permitted above, be liable to you for damages, including any general, special,
incidental or consequential damages arising out of the use or inability to use
the program (including but not limited to loss of data or data being rendered
inaccurate or losses sustained by you or third parties or a failure of the
program to operate with any other programs), even if such holder or other party
has been advised of the possibility of such damages.
