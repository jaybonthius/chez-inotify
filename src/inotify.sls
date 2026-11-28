(library (inotify)
  (export open-inotify inotify? inotify-close!
          inotify-add-watch! inotify-remove-watch!
          inotify-wait inotify-wake! inotify-read
          inotify-descriptors descriptors->inotify
          inotify-event? inotify-event-watch inotify-event-flags inotify-event-cookie inotify-event-name
          inotify-flag inotify-flags)
  (import (chezscheme))

  (define-enumeration inotify-flag
    (access modify attrib close-write close-nowrite open moved-from moved-to create delete
     delete-self move-self unmount queue-overflow ignored only-directory dont-follow
     exclude-unlinked mask-create mask-add directory oneshot)
    inotify-flags)

  (define flag-bits
    '((access . #x1) (modify . #x2) (attrib . #x4) (close-write . #x8) (close-nowrite . #x10)
      (open . #x20) (moved-from . #x40) (moved-to . #x80) (create . #x100) (delete . #x200)
      (delete-self . #x400) (move-self . #x800) (unmount . #x2000) (queue-overflow . #x4000)
      (ignored . #x8000) (only-directory . #x1000000) (dont-follow . #x2000000)
      (exclude-unlinked . #x4000000) (mask-create . #x10000000) (mask-add . #x20000000)
      (directory . #x40000000) (oneshot . #x80000000)))

  (define (flags->mask flags)
    (fold-left (lambda (mask name) (logor mask (cdr (assq name flag-bits)))) 0 (enum-set->list flags)))

  (define names->flags (enum-set-constructor (inotify-flags)))

  (define (mask->flags mask)
    (names->flags
      (fold-right (lambda (bit names) (if (zero? (logand mask (cdr bit))) names (cons (car bit) names)))
                  '() flag-bits)))

  (define-record-type (inotify make-inotify inotify?)
    (sealed #t)
    (fields descriptor wake (mutable open?)))

  (define-record-type inotify-event
    (sealed #t)
    (fields watch flags cookie name))

  (define c-inotify-init1
    (begin
      (load-shared-object #f)
      (foreign-procedure __errno "inotify_init1" (int) int)))
  (define c-eventfd (foreign-procedure __errno "eventfd" (unsigned int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-fcntl (foreign-procedure __errno (__varargs_after 2) "fcntl" (int int int) int))
  ;; A path lookup does not wait on the disk, so the path may be a Scheme
  ;; string, which a __collect_safe procedure cannot take.
  (define c-add-watch (foreign-procedure __errno "inotify_add_watch" (int utf-8 unsigned-32) int))
  (define c-rm-watch (foreign-procedure __errno "inotify_rm_watch" (int int) int))
  ;; These wait, so other threads may collect meanwhile; they take only
  ;; integers and foreign memory.
  (define c-poll (foreign-procedure __collect_safe __errno "poll" (uptr unsigned-long int) int))
  (define c-read (foreign-procedure __collect_safe __errno "read" (int uptr size_t) ssize_t))
  (define c-write (foreign-procedure __collect_safe __errno "write" (int uptr size_t) ssize_t))
  (define c-strerror (foreign-procedure "strerror" (int) string))

  (define cloexec #o2000000)
  (define dupfd-cloexec 1030)
  (define nonblock #o4000)
  (define pollin 1)
  (define eintr 4)
  (define eagain 11)
  (define enoent 2)
  (define eacces 13)
  (define event-header-size 16)
  (define read-size 65536)

  (define (system-error who errno irritants)
    (raise (condition (make-error) (make-who-condition who)
                      (make-message-condition (c-strerror errno)) (make-irritants-condition irritants))))

  (define (path-error who path errno)
    (raise (condition (cond
                        [(fx= errno enoent) (make-i/o-file-does-not-exist-error path)]
                        [(fx= errno eacces) (make-i/o-file-protection-error path)]
                        [else (make-i/o-filename-error path)])
                      (make-who-condition who)
                      (make-message-condition (c-strerror errno))
                      (make-irritants-condition (list path)))))

  (define (check-open who ino)
    (unless (inotify? ino)
      (assertion-violation who "not an inotify instance" ino))
    (unless (inotify-open? ino)
      (assertion-violation who "the inotify instance is closed" ino)))

  (define (open-inotify)
    (let-values ([(fd errno) (c-inotify-init1 (fxior cloexec nonblock))])
      (when (fx< fd 0) (system-error 'open-inotify errno '()))
      (let-values ([(wake errno) (c-eventfd 0 (fxior cloexec nonblock))])
        (when (fx< wake 0)
          (c-close fd)
          (system-error 'open-inotify errno '()))
        (make-inotify fd wake #t))))

  (define (inotify-close! ino)
    (unless (inotify? ino)
      (assertion-violation 'inotify-close! "not an inotify instance" ino))
    (when (inotify-open? ino)
      (inotify-open?-set! ino #f)
      (c-close (inotify-descriptor ino))
      (c-close (inotify-wake ino))))

  (define (duplicate fd)
    (let-values ([(copy errno) (c-fcntl fd dupfd-cloexec 0)])
      (when (fx< copy 0) (system-error 'inotify-descriptors errno '()))
      copy))

  ;; Copies, so the thread given them closes its own numbers and never one
  ;; another thread may still write to.
  (define (inotify-descriptors ino)
    (check-open 'inotify-descriptors ino)
    (let ([descriptor (duplicate (inotify-descriptor ino))])
      (values descriptor
              (guard (c [#t (c-close descriptor) (raise c)])
                (duplicate (inotify-wake ino))))))

  (define (descriptors->inotify descriptor wake)
    (unless (and (fixnum? descriptor) (fx>= descriptor 0))
      (assertion-violation 'descriptors->inotify "not a file descriptor" descriptor))
    (unless (and (fixnum? wake) (fx>= wake 0))
      (assertion-violation 'descriptors->inotify "not a file descriptor" wake))
    (make-inotify descriptor wake #t))

  (define (inotify-add-watch! ino path flags)
    (check-open 'inotify-add-watch! ino)
    (unless (string? path)
      (assertion-violation 'inotify-add-watch! "not a string" path))
    (unless (and (enum-set? flags) (enum-set-subset? flags (enum-set-universe (inotify-flags))))
      (assertion-violation 'inotify-add-watch! "not inotify flags" flags))
    (let-values ([(wd errno) (c-add-watch (inotify-descriptor ino) path (flags->mask flags))])
      (when (fx< wd 0) (path-error 'inotify-add-watch! path errno))
      wd))

  (define (inotify-remove-watch! ino watch)
    (check-open 'inotify-remove-watch! ino)
    (unless (fixnum? watch)
      (assertion-violation 'inotify-remove-watch! "not a watch" watch))
    (let-values ([(result errno) (c-rm-watch (inotify-descriptor ino) watch)])
      (when (fx< result 0) (system-error 'inotify-remove-watch! errno (list watch)))))

  (define (seconds->milliseconds seconds)
    (exact (min #x7FFFFFFF (ceiling (* seconds 1000)))))

  ;; The wake counter is emptied as it is seen, so one inotify-wake! ends
  ;; one wait, and a wake made while no thread waits ends the next.
  (define (drain-wake! ino)
    (let ([counter (foreign-alloc 8)])
      (dynamic-wind
        void
        (lambda () (c-read (inotify-wake ino) counter 8))
        (lambda () (foreign-free counter)))))

  (define (inotify-wait ino seconds)
    (check-open 'inotify-wait ino)
    (unless (or (not seconds) (and (real? seconds) (>= seconds 0)))
      (assertion-violation 'inotify-wait "not a number of seconds" seconds))
    (let ([fds (foreign-alloc 16)])
      (dynamic-wind
        void
        (lambda ()
          (foreign-set! 'int fds 0 (inotify-descriptor ino))
          (foreign-set! 'short fds 4 pollin)
          (foreign-set! 'short fds 6 0)
          (foreign-set! 'int fds 8 (inotify-wake ino))
          (foreign-set! 'short fds 12 pollin)
          (foreign-set! 'short fds 14 0)
          (let-values ([(n errno) (c-poll fds 2 (if seconds (seconds->milliseconds seconds) -1))])
            (cond
              [(fx> n 0)
               (unless (fxzero? (foreign-ref 'short fds 14))
                 (drain-wake! ino))
               (not (fxzero? (foreign-ref 'short fds 6)))]
              [(or (fxzero? n) (fx= errno eintr)) #f]
              [else (system-error 'inotify-wait errno '())])))
        (lambda () (foreign-free fds)))))

  (define (inotify-wake! ino)
    (check-open 'inotify-wake! ino)
    (let ([one (foreign-alloc 8)])
      (dynamic-wind
        void
        (lambda ()
          (foreign-set! 'unsigned-64 one 0 1)
          (c-write (inotify-wake ino) one 8))
        (lambda () (foreign-free one))))
    (void))

  (define (event-name buffer start length)
    (let ([end (let loop ([end (fx+ start length)])
                 (if (and (fx> end start) (fxzero? (foreign-ref 'unsigned-8 buffer (fx- end 1))))
                     (loop (fx- end 1))
                     end))])
      (and (fx> end start)
           (let ([bytes (make-bytevector (fx- end start))])
             (do ([i start (fx+ i 1)]) ((fx= i end))
               (bytevector-u8-set! bytes (fx- i start) (foreign-ref 'unsigned-8 buffer i)))
             (utf8->string bytes)))))

  (define (parse-events buffer size)
    (let loop ([at 0] [events '()])
      (if (fx>= at size)
          (reverse events)
          (let ([length (foreign-ref 'unsigned-32 buffer (fx+ at 12))])
            (loop (fx+ at event-header-size length)
                  (cons (make-inotify-event
                          (foreign-ref 'int buffer at)
                          (mask->flags (foreign-ref 'unsigned-32 buffer (fx+ at 4)))
                          (foreign-ref 'unsigned-32 buffer (fx+ at 8))
                          (event-name buffer (fx+ at event-header-size) length))
                        events))))))

  (define (inotify-read ino)
    (check-open 'inotify-read ino)
    (let ([buffer (foreign-alloc read-size)])
      (dynamic-wind
        void
        (lambda ()
          (let retry ()
            (let-values ([(n errno) (c-read (inotify-descriptor ino) buffer read-size)])
              (cond
                [(fx> n 0) (parse-events buffer n)]
                [(fx= errno eintr) (retry)]
                [(or (fxzero? n) (fx= errno eagain)) '()]
                [else (system-error 'inotify-read errno '())]))))
        (lambda () (foreign-free buffer)))))

  (record-writer (record-type-descriptor inotify)
    (lambda (ino p wr) (fprintf p "#<inotify ~a>" (inotify-descriptor ino)))))
