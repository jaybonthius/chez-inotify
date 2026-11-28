(import (chezscheme) (test) (inotify))

(define folder
  (let ([f (format "~a/chez-inotify-test-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define (in-folder name) (string-append folder "/" name))

(define (write-text! path text)
  (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
    (lambda (p) (put-string p text))))

(define (has? flag event) (enum-set-member? flag (inotify-event-flags event)))

;; Gathers events until one satisfies done?, and raises after 30 seconds,
;; so a missing event fails the test instead of hanging it.
(define (events-until ino done?)
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 30))])
    (let loop ([seen '()])
      (let ([left (time-difference deadline (current-time 'time-monotonic))])
        (cond
          [(exists done? seen) (reverse seen)]
          [(negative? (time-second left)) (errorf 'events-until "no event satisfied ~s within 30 s" done?)]
          [else
           (inotify-wait ino (+ (time-second left) (/ (time-nanosecond left) 1e9)))
           (loop (append (reverse (inotify-read ino)) seen))])))))

(define (named name kind) (lambda (e) (and (equal? name (inotify-event-name e)) (has? kind e))))

(define watched (inotify-flags close-write moved-to moved-from create delete delete-self))

(test "a file written in place in a watched folder reports its creation and its close after writing, by name"
  (let* ([ino (open-inotify)] [wd (inotify-add-watch! ino folder watched)])
    (write-text! (in-folder "a.txt") "one")
    (let ([events (events-until ino (named "a.txt" 'close-write))])
      (check (exists (named "a.txt" 'create) events))
      (check (exists (named "a.txt" 'close-write) events))
      (check (for-all (lambda (e) (eqv? wd (inotify-event-watch e))) events)))
    (inotify-close! ino)))

(test "a file written to a temporary name and renamed over the watched name reports moved-from and moved-to with one cookie"
  (let* ([ino (open-inotify)] [wd (inotify-add-watch! ino folder watched)])
    (write-text! (in-folder "a.tmp") "two")
    (rename-file (in-folder "a.tmp") (in-folder "a.txt"))
    (let* ([events (events-until ino (named "a.txt" 'moved-to))]
           [from (find (named "a.tmp" 'moved-from) events)]
           [to (find (named "a.txt" 'moved-to) events)])
      (check (and from to (= (inotify-event-cookie from) (inotify-event-cookie to))))
      (check (> (inotify-event-cookie to) 0)))
    (inotify-close! ino)))

(test "a folder made in a watched folder is reported with the directory flag"
  (let ([ino (open-inotify)])
    (inotify-add-watch! ino folder watched)
    (mkdir (in-folder "sub"))
    (let ([made (find (named "sub" 'create) (events-until ino (named "sub" 'create)))])
      (check (and made (has? 'directory made))))
    (inotify-close! ino)))

(test "watching a folder that does not exist raises a does-not-exist error naming the path; only-directory refuses a file"
  (let ([ino (open-inotify)])
    (check-raises i/o-file-does-not-exist-error? (inotify-add-watch! ino (in-folder "missing/") watched))
    (check-equal? (list (in-folder "missing"))
      (guard (c [(i/o-filename-error? c) (condition-irritants c)])
        (inotify-add-watch! ino (in-folder "missing") watched)))
    (check-raises i/o-filename-error?
      (inotify-add-watch! ino (in-folder "a.txt") (enum-set-union watched (inotify-flags only-directory))))
    (inotify-close! ino)))

(test "a wait with nothing to report returns #f after its time; inotify-read then finds nothing"
  (let ([ino (open-inotify)])
    (inotify-add-watch! ino folder watched)
    (check-equal? #f (inotify-wait ino 0.05))
    (check-equal? '() (inotify-read ino))
    (inotify-close! ino)))

(test "inotify-wake! from another thread ends a wait that has no time limit; wakes made before a wait end that one wait only"
  (let ([ino (open-inotify)])
    (inotify-add-watch! ino folder watched)
    (fork-thread (lambda () (inotify-wake! ino)))
    (check-equal? #f (inotify-wait ino #f))
    (check-equal? #f (inotify-wait ino 0))
    (inotify-wake! ino)
    (inotify-wake! ino)
    (check-equal? #f (inotify-wait ino #f))
    (check-equal? #f (inotify-wait ino 0))
    (inotify-close! ino)))

(test "a wait returns #t once an event is ready"
  (let ([ino (open-inotify)])
    (inotify-add-watch! ino folder watched)
    (write-text! (in-folder "b.txt") "b")
    (check-equal? #t (inotify-wait ino 5))
    (check (pair? (inotify-read ino)))
    (inotify-close! ino)))

(test "a removed watch reports ignored and nothing after; removing it again raises"
  (let* ([ino (open-inotify)] [wd (inotify-add-watch! ino folder watched)])
    (inotify-remove-watch! ino wd)
    (let ([events (events-until ino (lambda (e) (has? 'ignored e)))])
      (check (exists (lambda (e) (and (has? 'ignored e) (= wd (inotify-event-watch e)))) events)))
    (write-text! (in-folder "c.txt") "c")
    (check-equal? #f (inotify-wait ino 0))
    (check-raises error? (inotify-remove-watch! ino wd))
    (inotify-close! ino)))

(test "watching a folder again with mask-add widens its watch and returns the same descriptor"
  (let* ([ino (open-inotify)]
         [wd (inotify-add-watch! ino folder (inotify-flags create))]
         [again (inotify-add-watch! ino folder (inotify-flags close-write mask-add))])
    (check-equal? wd again)
    (write-text! (in-folder "d.txt") "d")
    (check (exists (named "d.txt" 'close-write) (events-until ino (named "d.txt" 'close-write))))
    (inotify-close! ino)))

(test "a watched folder that is removed reports delete-self, then ignored"
  (let* ([sub (in-folder "gone")] [_ (mkdir sub)] [ino (open-inotify)] [wd (inotify-add-watch! ino sub watched)])
    (delete-directory sub)
    (let ([events (events-until ino (lambda (e) (has? 'ignored e)))])
      (check (exists (lambda (e) (has? 'delete-self e)) events))
      (check (exists (lambda (e) (and (has? 'ignored e) (= wd (inotify-event-watch e)))) events)))
    (inotify-close! ino)))

(define (read-number path)
  (call-with-port (open-input-file path) read))

(test "more events than the kernel queues report queue-overflow, with watch -1 and no name"
  (let ([ino (open-inotify)] [sub (in-folder "many")] [limit (read-number "/proc/sys/fs/inotify/max_queued_events")])
    (mkdir sub)
    (inotify-add-watch! ino sub (inotify-flags create))
    (do ([i 0 (+ i 1)]) ((> i limit))
      (close-port (open-file-output-port (format "~a/~a" sub i) (file-options no-fail))))
    (let ([overflow (find (lambda (e) (has? 'queue-overflow e))
                          (events-until ino (lambda (e) (has? 'queue-overflow e))))])
      (check (and overflow (= -1 (inotify-event-watch overflow)) (not (inotify-event-name overflow)))))
    (inotify-close! ino)
    (for-each (lambda (name) (delete-file (string-append sub "/" name))) (directory-list sub))
    (delete-directory sub)))

(define (remove-duplicates items)
  (fold-right (lambda (x kept) (if (memv x kept) kept (cons x kept))) '() items))

(define (close-on-exec? fd)
  (let ([p (open-input-file (format "/proc/self/fdinfo/~a" fd))])
    (let loop ()
      (let ([line (get-line p)])
        (cond
          [(eof-object? line) (close-port p) #f]
          [(and (> (string-length line) 6) (string=? "flags:" (substring line 0 6)))
           (close-port p)
           (odd? (quotient (string->number (list->string (filter char-numeric? (string->list line))) 8) #o2000000))]
          [else (loop)])))))

(test "inotify-descriptors gives close-on-exec copies, which descriptors->inotify makes a second instance of, for a thread handed only plain data; each closes only its own"
  (let ([ino (open-inotify)])
    (inotify-add-watch! ino folder watched)
    (let-values ([(fd wake) (inotify-descriptors ino)])
      (check (for-all fixnum? (list fd wake)))
      (check (for-all close-on-exec? (list fd wake)))
      (let-values ([(fd2 wake2) (inotify-descriptors ino)])
        (check-equal? 4 (length (remove-duplicates (list fd wake fd2 wake2))))
        (inotify-close! (descriptors->inotify fd2 wake2)))
      (let ([other (descriptors->inotify fd wake)])
        (inotify-close! ino)
        (write-text! (in-folder "e.txt") "e")
        (check (exists (named "e.txt" 'close-write) (events-until other (named "e.txt" 'close-write))))
        (inotify-wake! other)
        (check-equal? #f (inotify-wait other #f))
        (inotify-close! other)))))


(test "a closed instance and bad arguments raise assertion violations; closing twice does nothing"
  (let ([ino (open-inotify)])
    (check-raises assertion-violation? (inotify-add-watch! ino 'folder watched))
    (check-raises assertion-violation? (inotify-add-watch! ino folder '(create)))
    (check-raises assertion-violation? (inotify-wait ino -1))
    (check-raises assertion-violation? (descriptors->inotify -1 3))
    (inotify-close! ino)
    (inotify-close! ino)
    (check-raises assertion-violation? (inotify-read ino))
    (check-raises assertion-violation? (inotify-add-watch! ino folder watched))
    (check-raises assertion-violation? (inotify-wake! ino))))

(for-each (lambda (name) (delete-file (in-folder name)))
          (filter (lambda (name) (not (file-directory? (in-folder name)))) (directory-list folder)))
(for-each (lambda (name) (delete-directory (in-folder name)))
          (directory-list folder))
(delete-directory folder)
