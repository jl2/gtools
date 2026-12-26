;; Copyright (c) 2025 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :gtools)

(defun make-movie (image-file-directory
                   &key

                     (image-file-base "frame")
                     (image-file-digits 8)
                     (image-file-type "png")

                     (image-file-template (make-pathname
                                           :name (format nil
                                                         "~a%0~ad"
                                                         image-file-base
                                                         image-file-digits)
                                           :type image-file-type
                                           :defaults image-file-directory))

                     (movie-file-base "movie")
                     (movie-file-type "mp4")
                     (output-file-name (make-pathname :name movie-file-base
                                                      :type movie-file-type
                                                      :defaults image-file-directory))

                     (mp3-file-name nil)
                     (image-fps 30)
                     (final-fps image-fps)
                     (bit-rate (* 64 1024 1024))

                     (delete-output-if-exists t)
                     (delete-images t)
                     (open-with "mpv"))
  "Run ffmpeg to create a silent movie, then run it again to add an MP3 soundtrack.
The :image-file* parameters are used to build a template string for ffmpeg.

When :delete-images is t, files matching <directory>/<image-file-base>*.<image-file-type> are removed after creating the soundless MP4."

    ;; Why is this in two steps?
  (let ((movie-command (if mp3-file-name
              (format nil
                      "ffmpeg -r ~d -i \"~a\" -i \"~a\" -codec copy -shortest -b:v ~d -r ~d \"~a\""
                      image-fps
                      (uiop:native-namestring image-file-template)
                      (uiop:native-namestring mp3-file-name)
                      bit-rate
                      final-fps
                      (uiop:native-namestring output-file-name))
              ;; otherwise it just moves the tmp video to output-file-name
              (format nil
                  "ffmpeg -r ~d -i \"~a\" -b ~a -q 4 -r ~d \"~a\""
                  image-fps
                  (uiop:native-namestring image-file-template)
                  bit-rate
                  final-fps
                  (uiop:native-namestring output-file-name)))))

    (format t "Running: ~a~%" movie-command)

    (when (and delete-output-if-exists  (probe-file output-file-name))
      (delete-file output-file-name))

    (uiop:run-program movie-command
                      :output *standard-output*
                      :error *standard-output*)

    (gt:maybe-open output-file-name :with open-with)


    (when delete-images
      (let* ((all-file-path (make-pathname
                             :name (format nil
                                           "~a*"
                                           image-file-base)
                             :type image-file-type))
             (rm-cmd (format nil "find ~a -name ~s -exec rm {} \";\""
                             (uiop:native-namestring image-file-directory)
                             (uiop:native-namestring all-file-path)
                             )))
        (format t "Running: ~a~%" rm-cmd)
        (uiop:run-program rm-cmd
                          :output *standard-output*
                          :error *standard-output*)))))

(defun stream-movie (output-directory
                   &key
                     (image-format "svg")
                     (movie-file-base "movie")
                     (movie-file-type "mp4")
                     (movie-sequence-number 0)
                     (base-name (format nil
                                        "~a-~a"
                                        movie-file-base
                                        movie-sequence-number))
                     (output-file-name (make-pathname
                                        :name base-name
                                        :type movie-file-type
                                        :defaults output-directory))
                     (mp3-file-name nil)
;;                     (input-format "svg_pipe")
                     (image-fps 30)
                     (final-fps 30)
                     (bit-rate (* 32 1024 1024)))
  "Run ffmpeg and pipe images to it.  (Not yet working :-())
Write images (like SVG) to the returned process's stdin stream and close it when done."

  ;; The idea here is to launch ffmpeg and write images to its stdin
  (let ((movie-command
          (if mp3-file-name
              (format nil
                      "ffmpeg -hide_banner -loglevel error -r ~d -f ~a -c:v ~a -i - -i \"~a\" -codec copy -shortest -b:a copy -b:v ~a -q 4 -r ~d -f mp4 \"~a\""
                      image-fps
                      ;; Can it be just one of these?
                      (if (string= image-format "svg")
                          "svg_pipe"
                          "image2pipe")
                      image-format
                      (uiop:native-namestring mp3-file-name)
                      bit-rate
                      final-fps
                      (uiop:native-namestring output-file-name))
              (format nil
                      "ffmpeg -hide_banner -loglevel error -r ~d -f ~a -c:v ~a -i - -b:v ~a -q 4 -r ~d -f mp4 \"~a\""
                      image-fps
                      (if (string= image-format "svg")
                          "svg_pipe"
                          "image2pipe")
                      image-format
                      bit-rate
                      final-fps
                      (uiop:native-namestring output-file-name)))))

    (format t "Running: ~a~%" movie-command)
    (uiop:launch-program movie-command :force-shell nil
                                       :ignore-error-status nil
                                       :input :stream
                                       :output *standard-output*
                                       :error :output)))



