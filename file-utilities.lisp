;; Copyright (c) 2025 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :gtools)

(defun maybe-open (filename &key (with :emacs))
  "Open filename in an external application.
:with :emacs will (find-file-other-window filename)
:with \"application\" open with application
:with t opens with xdg-open, start, or open
:with nil doesn't open.
"
  (cond
    ((null (probe-file filename))
     (error "~a does not exist!" filename))
    ((eq :emacs with)
     #+swank(when (and (find-package "swank")
                       (boundp 'swank:eval-in-emacs))
              (swank:eval-in-emacs
               `(cond
                  ((get-buffer ,(namestring filename))
                   (revert-buffer (get-buffer ,(namestring filename))))
                  (t (find-file-other-window ,(namestring filename)))))
              (swank:eval-in-emacs `(previous-window-any-frame)))
     #-swank (error "Can't open in Emacs without Swank."))
    ((eq :xnview with)
     (uiop:launch-program (format nil "xnview ~s &" (namestring filename))))

    ((stringp with)
     (uiop:launch-program (format nil "~a ~s &" with (namestring filename))))

    ((eq t with)
     (uiop:launch-program (format nil "xdg-open ~s &" (namestring filename))))))

(defun normalize-and-create-directories (path)
  "Utility function to make relative path names relative to the user's home directory to work with Cairo."
  (ensure-directories-exist path)
  (uiop:native-namestring path))

(defun recursive-find-files (directory &optional pattern)
  (concatenate 'list
               (uiop:directory-files directory pattern)
               (apply #'concatenate 'list
                      (lparallel:pmap 'list
                                      (lambda (path)
                                        (recursive-find-files path pattern))
                                      (uiop/filesystem:subdirectories directory)))))

;; (defun highest-file-number (pathname)
;;   (loop :for fn :in (uiop:directory-files pathname)
;;         :when (search (uiop)) (pathname-name)))
