;;; knessy-process.el --- Process helpers for Knessy  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Pavel Gurkov

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(require 'aio)
(require 'cl-lib)
(require 's)

(defvar knessy-shell-always-kill-error-buffers nil
  "If t, errored-out buffers are always killed, if nil only when there's no errors.")
(defvar knessy-shell-kill-success-buffers t
  "If t, buffers with command output are killed")

(defun knessy--make-callback-sentinel (f buf buferr &optional on-error)
 "Return a process sentinel that calls F when the process finishes.
F is a function of no arguments.
BUF is the output buffer of the process and BUFERR its standard error
buffer.
ON-ERROR, if non-nil, is a function of the event string and the text of
BUFERR, called when the process does not finish successfully.
The returned function takes the process PROC and the event string EV.
When EV is \"finished\\n\", call F, kill BUFERR and return the value of F.
BUFERR is killed even if F signals an error.
For any other event, show a message with the process name, command and
event, and do not call F.
That message mentions BUFERR for details, unless
`knessy-shell-always-kill-error-buffers' is non-nil, in which case
BUFERR is killed instead.
Then call ON-ERROR, if any, so whoever waits for the process can stop
waiting, with the text of BUFERR as it was before it was killed.
BUF is not killed by the sentinel."
  (lambda (proc ev)
    (cond ((s-equals? ev "finished\n")
           (unwind-protect
               (funcall f)
             (when (buffer-live-p buferr)
               (kill-buffer buferr))))
          (t
           (let* ((stderr-text (if (buffer-live-p buferr)
                                   (with-current-buffer buferr
                                     (s-trim (buffer-substring-no-properties (point-min) (point-max))))
                                 ""))
                  (msg (if knessy-shell-always-kill-error-buffers
                           (progn
                             (when (buffer-live-p buferr)
                               (kill-buffer buferr))
                             (format "Received event from process %s, command \"%s\": %s"
                                     (process-name proc)
                                     (process-command proc)
                                     ev))
                         (format "Received event from process %s, command \"%s\": %s; see buffer \"%s\" for details"
                                 (process-name proc)
                                 (process-command proc)
                                 ev
                                 (buffer-name buferr)))))
             (message "%s" msg)
             (when on-error
               (funcall on-error ev stderr-text)))))))

(defun knessy--make-process-filter-to-buffer (buf)
 "Return a process filter that writes the process output to BUF.
BUF is the destination buffer.
The returned function takes a process and an output string, and
prints the string into BUF with `princ', at the point of BUF."
  (lambda (proc string)
    (princ string buf)))

(defface knessy-log-face1
  '((default . (:foreground "black" :weight bold)))
  "Log face 1")

(defface knessy-log-face2
  '((default . (:foreground "teal" :weight bold)))
  "Log face 2")

(defface knessy-log-face3
  '((default . (:foreground "blue" :weight bold)))
  "Log face 3")

(defface knessy-log-face4
  '((default . (:inherit font-lock-function-name-face :weight bold)))
  "Log face 4")

(defvar knessy--log-faces '(knessy-log-face1
                            knessy-log-face2
                            knessy-log-face3
                            knessy-log-face4))

(defvar knessy--log-face-counter 0)

(defface knessy-ts-face
  '((default . (:inherit default :weight bold)))
  "Timestamp face")

(defun knessy--next-log-face ()
 "Pop the next face from `knessy--log-faces', round-robin.
Advance `knessy--log-face-counter', wrapping around at the end of the
list.
Return the face symbol."
  (prog1 (nth knessy--log-face-counter knessy--log-faces)
    (setq knessy--log-face-counter
          (mod (1+ knessy--log-face-counter) (length knessy--log-faces)))))

(defun knessy--make-line-filter (buf line-fn)
 "Return a process filter that splits the output into complete lines.
BUF is the buffer the lines are written to.
LINE-FN is a function of one argument, a complete line without the
newline.
The returned function takes a process PROC and an OUTPUT string.
It joins OUTPUT with the incomplete tail left in the process property
`knessy--line-buffer', stores the new incomplete tail back, and does
nothing if BUF is no longer live.
For each complete line, LINE-FN is called in BUF with point at
`point-max' and `inhibit-read-only' bound to t.
If point was at the end of BUF before the output arrived, it follows
the new end, as does the point of any window showing BUF."
  (lambda (proc output)
    (when (buffer-live-p buf)
      (let* ((pending (process-get proc 'knessy--line-buffer))
             (combined (concat pending output))
             (lines (split-string combined "\n"))
             (incomplete (car (last lines)))
             (complete (butlast lines)))
        (process-put proc 'knessy--line-buffer incomplete)
        (with-current-buffer buf
          (let ((inhibit-read-only t)
                (moving (= (point) (point-max))))
            (save-excursion
              (goto-char (point-max))
              (dolist (line complete) (funcall line-fn line)))
            (when moving
              (goto-char (point-max))
              (when-let* ((win (get-buffer-window buf 0)))
                (set-window-point win (point-max))))))))))


;; TODO (pgu, 19.05.2026): make another filter, with tabulated-list-mode and tablist-print-entry
(defun knessy--make-process-filter-logs (buf &optional name print-prefix? print-prefix-width)
 "Return a process filter that appends log lines to BUF.
BUF is the buffer receiving the lines.
NAME is the text shown in the prefix, as \"[NAME]\".
PRINT-PREFIX?, if non-nil, writes that prefix before each line.
PRINT-PREFIX-WIDTH is the width the prefix is padded to; it is needed
when PRINT-PREFIX? is non-nil.
Take the next face from `knessy--next-log-face' for the prefix, so each
filter created has its own face.
The filter is made with `knessy--make-line-filter'."
  (let ((face (knessy--next-log-face)))
    (knessy--make-line-filter
     buf
     (lambda (line)
       (when print-prefix?
         (insert
          (propertize (s-pad-right print-prefix-width " " (format "[%s]" name))
                      'face face)))
       (insert line "\n")))))

(defun knessy--make-process-filter-logs2 (buf &optional print-pod-prefix? pod-prefix-width print-ts? ts-format)
 "Return a process filter that reformats kubectl log lines into BUF.
Each line is expected to look like
\"[pod/POD/CONTAINER] TIMESTAMP MESSAGE\", which is what
`kubectl logs' prints with --prefix and --timestamps.
If a line does not match, messages are shown about it, and the match
data of the previous successful match is what gets used.
BUF is the buffer receiving the lines.
PRINT-POD-PREFIX?, if non-nil, writes \"[POD/CONTAINER] \" before each
message, in a face taken from `knessy--next-log-face'.
POD-PREFIX-WIDTH is the width that prefix is padded to.
PRINT-TS?, if non-nil, writes the timestamp in square brackets, in
`knessy-ts-face'.
TS-FORMAT is a `format-time-string' format for that timestamp; nil
means \"%Y-%m-%dT%H:%M:%S %z\".
The filter is made with `knessy--make-line-filter'."
  (let ((pod-face (knessy--next-log-face))
        (kubectl-log-prefix-regex (rx bol "[" (group (one-or-more (| letter "." "-"))) "/" (group (one-or-more (| letter digit "-"))) "/" (group (one-or-more (| letter digit "-"))) "]" (char whitespace) (group (one-or-more (| digit "-" ":" "T" "." "Z"))) (char whitespace) (group (zero-or-more anychar)))))
    (knessy--make-line-filter
     buf
     (lambda (line)
       (unless (string-match kubectl-log-prefix-regex line)
         (message "didn't match regex")
         (message line))
       (let* ((_ (match-string 1 line))
              (pod (match-string 2 line))
              (container (match-string 3 line))
              (ts (match-string 4 line))
              (msg (match-string 5 line))
              (timestamp (encode-time (parse-time-string ts)))
              ;; TODO (pgu, 20.05.2026): make this customizable
              (reformatted-ts (format-time-string (or ts-format "%Y-%m-%dT%H:%M:%S %z") timestamp)))
         (when print-pod-prefix?
           (insert
            (propertize (s-pad-right pod-prefix-width " " (format "[%s/%s] " pod container))
                        'face pod-face)))
         (when print-ts?
           (insert "[" (propertize reformatted-ts 'face 'knessy-ts-face) "] "))
         (insert msg "\n"))))))

;; TODO (pgu, 20.05.2026): move everything to knessy--shell-exec-async3
(defun knessy--shell-exec-async2 (cmd buf buferr callback &optional on-error)
 "Run the shell command CMD in the background and return the process.
BUF receives the standard output, and BUFERR the standard error.
CALLBACK is a function of no arguments, called when the process
finishes successfully.
ON-ERROR is optional, see `knessy--make-callback-sentinel'.
This is `knessy--shell-exec-async3' with a filter that just writes the
output into BUF."
  (knessy--shell-exec-async3
   cmd buf buferr
   (knessy--make-process-filter-to-buffer buf)
   callback
   nil
   on-error))

(defun knessy--shell-exec-async3 (cmd buf buferr filter callback &optional skip-query-on-exit on-error)
 "Run the shell command CMD in the background and return the process.
CMD is run with \"/bin/bash -c\", with the environment variable
KUBECONFIG set to `knessy-kubeconfig'.
BUF is the process buffer and BUFERR receives the standard error.
FILTER is the process filter function.
CALLBACK is a function of no arguments, called by the sentinel built
with `knessy--make-callback-sentinel' when the process finishes
successfully; BUFERR is killed then.
SKIP-QUERY-ON-EXIT, if non-nil, stops Emacs from asking for
confirmation about the process when exiting.
ON-ERROR is optional, a function called by the sentinel when the process
does not finish successfully, see `knessy--make-callback-sentinel'.
The process property `knessy--line-buffer' is initialised to an empty
string, for the line filters."
  (with-environment-variables (("KUBECONFIG" knessy-kubeconfig))
    (let* ((process (make-process
                     :name "knessy-shell-exec"
                     :command (list "/bin/bash" "-c" cmd)
                     :buffer buf
                     :stderr buferr
                     :filter filter
                     :sentinel (knessy--make-callback-sentinel callback buf buferr on-error))))
      (process-put process 'knessy--line-buffer "")
      (when skip-query-on-exit
        (set-process-query-on-exit-flag process nil))
      process)))

;; (defun knessy--shell-exec-async (cmd buf callback)
;;   (let* ((process (start-process-shell-command "knessy-shell-exec" nil cmd)))
;;     (set-process-filter process (knessy--make-process-filter-to-buffer buf))
;;     (set-process-sentinel process (knessy--make-callback-sentinel callback))))

(defun knessy--shell-exec (cmd buf &optional mix-stderr)
 "Run the shell command CMD synchronously and return its exit status.
CMD is run with `call-process-shell-command', with the environment
variable KUBECONFIG set to `knessy-kubeconfig'.
BUF is the buffer receiving the output.
MIX-STDERR, if non-nil, makes the call use the destination (BUF t)
rather than BUF, which is how standard error is routed.
Without it, only BUF is given as the destination."
  (with-environment-variables (("KUBECONFIG" knessy-kubeconfig))
    (call-process-shell-command cmd
                                nil
                                (if mix-stderr
                                    (list buf t)
                                  buf)
                                nil)))

;; TODO: look into (with-temp-buffer) macro instead of using named buffers
;; to check this, refresh tablist _quickly_ with <g> <g> for example -- it attempts to kill a buffer with process still attached
;; which is definitely not what we want

;; async read: https://github.com/Silex/docker.el/blob/master/docker-volume.el#L88-L92 , https://github.com/skeeto/emacs-aio/issues/1
;; https://github.com/skeeto/emacs-aio/issues/19
(cl-defun knessy--shell-exec-aio (cmd buf buferr callback)
 "Run CMD in the background and return an `aio' promise for it.
CMD, BUF and BUFERR are as in `knessy--shell-exec-async2'.
CALLBACK is a function of no arguments; when the process finishes
successfully it is passed to `aio-resolve' to resolve the promise.
If the process does not finish successfully (kubectl exits non-zero, or
the process is killed), the promise is rejected with a `user-error' that
carries the process event and what the process wrote to BUFERR, so
awaiting the promise signals instead of waiting forever.
The command and buffer names are logged at level 3."
  (knessy--log 3 (format "Running %s, output: %s, stderr: %s"
                         cmd
                         (buffer-name buf)
                         (buffer-name buferr)))
  (let ((promise (aio-promise)))
    (prog1 promise
      (knessy--shell-exec-async2
       cmd buf buferr
       (lambda ()
         (aio-resolve
          promise
          callback))
       (lambda (ev stderr-text)
         (aio-resolve
          promise
          (lambda ()
            (user-error "%s: %s"
                        (s-trim ev)
                        (if (s-blank? stderr-text)
                            "no error output"
                          stderr-text)))))))))

(provide 'knessy-process)

;;; knessy-process.el ends here
