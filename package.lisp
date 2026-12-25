;; Copyright (c) 2025 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(defpackage :gtools

  (:nicknames :gt)
  (:local-nicknames (#:c #:cl-cairo2))
  (:use #:cl
        #:alexandria
        #:3d-vectors
        #:3d-matrices
        )

  (:export #:maybe-open
           #:normalize-and-create-directories

           #:make-movie
           #:stream-movie
           #:recursive-find-files

           #:make-mat4
           #:make-quaternion
           #:qrotate
           #:q+
           #:q-
           #:q*
           #:q=
           #:qinv
           #:vec3-quaternion-rotate

           #:read-mp3-file
           #:mp3-file
           #:mp3-left-channel
           #:mp3-right-channel
           #:mp3-element-type
           #:mp3-sample-rate
           #:mp3-samples
           #:mp3-channels
           #:mp3-mpg123-type
           #:mp3-duration-in-seconds
           #:mp3-sample-index-for-time
           #:mp3-channel-index-for-time
           ))
