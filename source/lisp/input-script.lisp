;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

;;;; Page script for the renderer. Parenscript is the source. The helper reads
;;;; the compiled string from the user-data directory. Chromium forwards that
;;;; path and does not forward a custom switch.

(in-package :cef)

(defun input-script ()
  "Return the JavaScript installed in every page when its context is created.
Mouse, wheel, and hover events go through `window.cefQuery', which a page
Content-Security-Policy cannot block. The top frame also reports scrolling.
Once scrolling has stopped, an image load or a DOM insertion asks for a
settled page. A timer reads the scroll size, because neither observer reports
it, and asks again when the document has grown."
  (ps:ps
    ((lambda ()
       (block nil
       (when (ps:@ window __cl-cef-input)
         (return-from nil))
       (setf (ps:@ window __cl-cef-input) t)
       (defun send (payload)
         (unless (ps:@ window cef-query)
           (return-from send))
         (ps:chain window
                   (cef-query (ps:create :request (ps:chain *json* (stringify payload))
                                         :persistent ps:false
                                         on-success (lambda () nil)
                                         on-failure (lambda () nil)))))
       (ps:chain document
                 (add-event-listener
                  "mousedown"
                  (lambda (event)
                    (send (ps:create :kind "button"
                                     :button (ps:@ event button)
                                     :shift (ps:@ event shift-key)
                                     :control (ps:@ event ctrl-key)
                                     :alt (ps:@ event alt-key)
                                     :meta (ps:@ event meta-key))))
                  t))
       (ps:chain document
                 (add-event-listener
                  "wheel"
                  (lambda (event)
                    (send (ps:create :kind "wheel"
                                     :dx (ps:@ event delta-x)
                                     :dy (ps:@ event delta-y)
                                     :shift (ps:@ event shift-key)
                                     :control (ps:@ event ctrl-key)
                                     :alt (ps:@ event alt-key)
                                     :meta (ps:@ event meta-key))))
                  t))
       (ps:chain document
                 (add-event-listener
                  "mouseover"
                  (lambda (event)
                    (let ((node (ps:@ event target))
                          (href ""))
                      (loop while (and node (not href))
                            do (if (ps:@ node href)
                                   (setf href (ps:@ node href))
                                   (setf node (ps:@ node parent-element))))
                      (when href
                        (send (ps:create :kind "hover" :url href)))))
                  t))
       (unless (eql window (ps:@ window top))
         (return-from nil))
       (let ((scrolling ps:false)
             (scroll-timer 0)
             (scheduled ps:false)
             (last-bucket -1)
             (dirty ps:false)
             (quiet-timer 0)
             (seen ps:false)
             (last-h 0)
             (last-w 0)
             (last-n -1)
             (last-img 0)
             (image-loads 0))
         (defun scroll-size ()
           (let ((element (or (ps:@ document scrolling-element)
                              (ps:@ document document-element))))
             (list (or (and element (ps:@ element scroll-height)) 1)
                   (or (and element (ps:@ element scroll-width)) 1))))
         (defun fingerprint ()
           (let ((images (ps:@ document images))
                 (n 0)
                 (size (scroll-size)))
             (dotimes (i (ps:@ images length))
               (let ((image (aref images i)))
                 (when (and (ps:@ image complete) (ps:@ image natural-width))
                   (incf n))))
             (list (aref size 0) (aref size 1) n image-loads)))
         (defun remember (fp)
           (setf seen t
                 last-h (aref fp 0)
                 last-w (aref fp 1)
                 last-n (aref fp 2)
                 last-img (aref fp 3)))
         (defun changed (fp)
           (or (not seen)
               (/= (aref fp 0) last-h)
               (/= (aref fp 1) last-w)
               (/= (aref fp 2) last-n)
               (/= (aref fp 3) last-img)))
         (defun settle ()
           (when (or scrolling (not dirty))
             (return-from settle))
           (setf dirty ps:false)
           (let ((fp (fingerprint)))
             (unless (changed fp)
               (return-from settle))
             (remember fp)
             (send (ps:create :kind "page-settled"))))
         (defun arm (reset)
           (when quiet-timer
             (unless reset
               (return-from arm))
             (clear-timeout quiet-timer)
             (setf quiet-timer 0))
           (setf quiet-timer
                 (set-timeout (lambda ()
                                (block nil
                                  (setf quiet-timer 0)
                                  (when scrolling
                                    (arm ps:false)
                                    (return-from nil))
                                  (settle)))
                              500)))
         (defun poke (reset)
           (setf dirty t)
           (arm reset))
         (defun on-scroll ()
           (setf scrolling t)
           (when scroll-timer
             (clear-timeout scroll-timer))
           (setf scroll-timer
                 (set-timeout (lambda ()
                                (setf scrolling ps:false
                                      scroll-timer 0
                                      dirty t)
                                (when quiet-timer
                                  (clear-timeout quiet-timer)
                                  (setf quiet-timer 0))
                                (settle))
                              500))
           (when scheduled
             (return-from on-scroll))
           (setf scheduled t)
           (request-animation-frame
            (lambda ()
              (block nil
                (setf scheduled ps:false)
                (let* ((height (aref (scroll-size) 0))
                       (bucket (ps:chain |Math|
                                         (round (/ (* (or (ps:@ window scroll-y) 0) 400)
                                                   height)))))
                  (when (eql bucket last-bucket)
                    (return-from nil))
                  (setf last-bucket bucket)
                  (send (ps:create :kind "page-scroll")))))))
         (defun on-image (event)
           (let ((target (ps:@ event target)))
             (when (and target (eql (ps:@ target local-name) "img"))
               (poke t))))
         ;; img elements inside a shadow root never reach document.images or a
         ;; window load listener. YouTube paints its thumbnails that way.
         (defun note-image-entries (entries)
           (let ((added 0))
             (dotimes (i (ps:@ entries length))
               (let ((kind (ps:@ (aref entries i) initiator-type)))
                 (when (or (eql kind "img") (eql kind "image"))
                   (incf added))))
             (when (> added 0)
               (incf image-loads added)
               (poke t))))
         (ps:chain window (add-event-listener "scroll" on-scroll t))
         (ps:chain window (add-event-listener "load" on-image t))
         (when (and (ps:@ window |MutationObserver|)
                    (ps:@ document document-element))
           (let ((observer (ps:new (|MutationObserver| (lambda () (poke ps:false))))))
             (ps:chain observer
                       (observe (ps:@ document document-element)
                                (ps:create child-list t :subtree t)))))
         (when (ps:@ window |PerformanceObserver|)
           (ps:try (let ((resources (ps:new (|PerformanceObserver|
                                             (lambda (list)
                                               (note-image-entries
                                                (ps:chain list (get-entries))))))))
                     (ps:chain resources
                               (observe (ps:create :type "resource" :buffered t))))
             (:catch (error)
               nil)))
         ;; Layout can grow after the nodes we can see are already in place.
         (set-interval (lambda ()
                         (block nil
                           (when scrolling
                             (return-from nil))
                           (let ((size (scroll-size)))
                             (when (or (/= (aref size 0) last-h)
                                       (/= (aref size 1) last-w))
                               (poke ps:false)))))
                       500)
         (setf (ps:@ window __cl-cef-page) (ps:create))
         (ps:chain |Object|
                   (define-property (ps:@ window __cl-cef-page)
                                    "scrolling"
                                    (ps:create :get (lambda () scrolling))))
         (poke t)))))))

(defun write-input-script (directory)
  "Write the page input script into DIRECTORY for the helper to read."
  (alexandria:write-string-into-file
   (input-script)
   (uiop:merge-pathnames* "cl-cef-input-script"
                          (uiop:ensure-directory-pathname directory))
   :if-exists :supersede
   :if-does-not-exist :create))
