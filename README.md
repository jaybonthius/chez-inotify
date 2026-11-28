# chez-inotify

Linux's inotify for threaded Chez Scheme 10.4.1: watch files and folders and read what changed in them. It binds the C library with `foreign-procedure` and needs no C of its own.

```scheme
(import (chezscheme) (inotify))

(define ino (open-inotify))
(define watch (inotify-add-watch! ino "/home/ada/notes" (inotify-flags close-write moved-to create delete)))

(let loop ()
  (let-values ([(ready? wakes) (inotify-wait ino #f)])
    (when ready?
      (for-each (lambda (e)
                  (printf "~a ~s\n" (inotify-event-name e) (enum-set->list (inotify-event-flags e))))
                (inotify-read ino))))
  (loop))
```

| Form | What it does |
|---|---|
| `(open-inotify)` | a new inotify instance, its descriptor close-on-exec and non-blocking, with a wake descriptor of its own (an eventfd) |
| `(inotify-close! ino)` | closes both descriptors; closing twice does nothing |
| `(inotify-flags name ...)`, `(inotify-flag name)` | an enumeration set of flags, checked when the form is expanded: `access`, `modify`, `attrib`, `close-write`, `close-nowrite`, `open`, `moved-from`, `moved-to`, `create`, `delete`, `delete-self`, `move-self` (events); `only-directory`, `dont-follow`, `exclude-unlinked`, `mask-create`, `mask-add`, `oneshot` (how to watch); `unmount`, `queue-overflow`, `ignored`, `directory` (only in events) |
| `(inotify-add-watch! ino path flags)` | watches `path`, a string, and returns the watch's descriptor, a fixnum; watching a path again gives the same one. Raises `&i/o-file-does-not-exist`, `&i/o-file-protection` or `&i/o-filename` with the system's message when the kernel refuses, as when the folder is missing or the user's watch limit is reached |
| `(inotify-remove-watch! ino watch)` | stops a watch; the kernel then reports `ignored` for it. Raises when the watch is gone |
| `(inotify-wait ino seconds)` | waits until events are ready to read or a wake comes, `seconds` at most, or with no limit when `seconds` is `#f`. Returns two values: `#t` when events are ready, else `#f`, as after the time or when a signal interrupts the wait; and the number of wakes it took, 0 or more |
| `(inotify-wake! ino)` | makes a waiting `inotify-wait` return, from any thread; each wake is counted by exactly one wait, the next to end |
| `(inotify-read ino)` | events ready, oldest first, without waiting: as many as fit in 64 KiB, so a caller reads again until it gets `'()` |
| `inotify-event-watch`, `inotify-event-flags`, `inotify-event-cookie`, `inotify-event-name` | an event's watch descriptor (-1 for `queue-overflow`), its flags as an enumeration set, the cookie that pairs a `moved-from` with its `moved-to`, and the name of the entry in a watched folder, or `#f` |
| `(inotify-descriptors ino)`, `(descriptors->inotify descriptor wake)` | the two descriptors as two values, and an instance on them: for a thread that may be handed only plain data |

Adding and removing watches and reading or waiting may happen on different threads at once. Close an instance only once no other thread will use its descriptors: a number closed is soon another file's, and a late `inotify-wake!` would write into it. A thread that waits can learn when that is by counting wakes: if every other thread wakes it before each message it sends, it takes one message for each wake its wait reports, and so takes the last message after the last wake. `inotify-wait` and `inotify-read` let other threads collect while they wait; `inotify-add-watch!` passes the path as a Scheme string, which such a call cannot take, and does not wait on the disk. A watch on a file ends when another program renames a new file over it, so a program that follows a file's content watches its folder and picks out the file's name.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`. Programs import `(inotify)` with `--libdirs /path/to/chez-inotify/src::/path/to/chez-inotify/build/obj/src`. `CAP` prefixes every build and test process.
