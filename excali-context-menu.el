;;; excali-context-menu.el --- Right-click context menu for Excali  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yibie, nhannht
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Right-click opens a context menu tailored to what was clicked (node,
;; attachment card, two selected nodes, or empty canvas).  Right-dragging
;; past a small threshold continues to pan the view just like before.

;;; Code:

(require 'excali-core)
(require 'excali-view)
(require 'excali-select)
(require 'excali-hit)
(require 'excali-edit)
(require 'excali-flowchart)
(require 'excali-mindmap)
(require 'excali-actions)

(declare-function excali-board-open-attachment "excali-board-ui")
(declare-function excali-board-insert-attachment "excali-board-ui")
(declare-function excali-board-insert-attachment-at-location "excali-board-ui")
(declare-function excali-board-set-attachment-location "excali-board-ui")
(declare-function excali-board-connect "excali-board-ui")
(declare-function excali-board-edit "excali-board")
(declare-function excali-board-media-data "excali-board-media")
(declare-function excali-style "excali-style")
(declare-function excali-zoom-to-fit "excali-actions")
(declare-function excali-toggle-grid "excali-actions")
(declare-function excali-toggle-theme "excali-actions")
(declare-function excali-delete-selected "excali-actions")
(declare-function excali--pan-drag "excali-edit")
(declare-function excali--insert-text "excali-edit")

(defconst excali-context-menu--drag-threshold 4
  "Minimum pixel movement before right-down switches to panning.")

(defun excali-context-menu--build (hit)
  "Return an `x-popup-menu' specification for HIT (or nil for empty canvas)."
  (let* ((card (and hit (if (equal (excali--get hit 'type) "text")
                            (excali--container-of hit)
                          hit)))
         (nodes (seq-remove #'excali--bound-text-p excali--selection))
         (two-nodes (and (= (length nodes) 2)
                         (seq-every-p #'excali--flowchart-node-p nodes)))
         (is-board (derived-mode-p 'excali-board-mode))
         (has-attachment (and card
                              (or (and (fboundp 'excali-board-media-data)
                                       (excali-board-media-data card))
                                  (alist-get 'excaliBoardAttachment
                                             (excali--get card 'customData)))))
         items)
    (cond
     (two-nodes
      (when is-board
        (push '("Connect with Arrow" . connect) items))
      (push '("Edit Style / Color..." . style) items)
      (push '("Delete Selected" . delete) items))
     (card
      (when (excali--flowchart-node-p card)
        (push '("Add Child Node (TAB)" . add-child) items)
        (push '("Add Sibling Node (S-RET)" . add-sibling) items)
        (push '("Fold / Unfold Subtree (S-TAB)" . toggle-fold) items)
        (push '("Tidy Mindmap Tree (C-c C-t)" . tidy) items))
      (push '("Edit Text (RET)" . edit-text) items)
      (when has-attachment
        (push '("Open Attachment / Jump (C-c C-f)" . open-attachment) items)
        (when is-board
          (push '("Set Line / Heading / Timestamp..." . set-location) items)))
      (when is-board
        (push '("Edit Card Source (C-c C-e)" . board-edit) items))
      (push '("Style / Color... (s)" . style) items)
      (push '("Delete (DEL)" . delete) items))
     (t
      (push '("New Mindmap Node Here" . new-node) items)
      (push '("Insert Text Here" . insert-text) items)
      (when is-board
        (push '("Attach File... (C-c C-a)" . attach-file) items)
        (push '("Attach with Line / Timestamp... (C-c C-A)" . attach-location) items))
      (push '("Zoom to Fit (!)" . zoom-fit) items)
      (push '("Toggle Grid" . toggle-grid) items)
      (push '("Toggle Dark Mode" . toggle-theme) items)))
    (list "Excali" (cons "" (nreverse items)))))

(defun excali-context-menu--dispatch (choice scene-xy)
  "Run context menu CHOICE at SCENE-XY."
  (pcase choice
    ('add-child (excali-mindmap-add-child))
    ('add-sibling (excali-mindmap-add-sibling))
    ('toggle-fold (excali-mindmap-toggle-fold))
    ('tidy (excali-mindmap-tidy))
    ('edit-text (excali-edit-text))
    ('open-attachment (excali-board-open-attachment))
    ('set-location (excali-board-set-attachment-location))
    ('board-edit (excali-board-edit))
    ('connect (call-interactively #'excali-board-connect))
    ('attach-file (call-interactively #'excali-board-insert-attachment))
    ('attach-location (call-interactively #'excali-board-insert-attachment-at-location))
    ('style (call-interactively #'excali-style))
    ('delete (excali-delete-selected))
    ('new-node
     (let ((node (excali--make-element
                  "rectangle" (car scene-xy) (cdr scene-xy)
                  '(width . 180.0) '(height . 64.0)
                  '(backgroundColor . "#ffffff") '(fillStyle . "solid")
                  '(roundness . ((type . 3) (value . 8)))
                  '(strokeWidth . 1) '(roughness . 0))))
       (setq excali--elements (append excali--elements (list node)))
       (excali--deselect)
       (excali--select (list node))
       (excali--commit)
       (excali--render)
       (excali--edit-container-text node)))
    ('insert-text (excali--insert-text (car scene-xy) (cdr scene-xy)))
    ('zoom-fit (excali-zoom-to-fit))
    ('toggle-grid (excali-toggle-grid))
    ('toggle-theme (excali-toggle-theme))))

;;;###autoload
(defun excali-mouse-right (event)
  "Open a context menu on right-click at EVENT, or pan on right-drag."
  (interactive "e")
  (excali--select-event-view event)
  (let* ((start-pos (event-start event))
         (start-px (posn-object-x-y start-pos))
         (scene-xy (excali--event-scene-xy event))
         (dragging nil))
    (catch 'done
      (while t
        (let ((ev (read-event)))
          (cond
           ((mouse-movement-p ev)
            (when-let* ((cur (posn-object-x-y (event-start ev)))
                        (start-px)
                        ((or (> (abs (- (car cur) (car start-px)))
                                excali-context-menu--drag-threshold)
                             (> (abs (- (cdr cur) (cdr start-px)))
                                excali-context-menu--drag-threshold))))
              (setq dragging t)
              (throw 'done nil)))
           ((and (eq (event-basic-type ev) 'mouse-3)
                 (not (memq 'down (event-modifiers ev))))
            (throw 'done nil))
           (t
            (push ev unread-command-events)
            (throw 'done nil))))))
    (if dragging
        (excali--pan-drag event 'mouse-3)
      (let* ((hit (excali--hit scene-xy))
             (card (and hit (if (equal (excali--get hit 'type) "text")
                                (excali--container-of hit)
                              hit))))
        (when (and card (not (excali--selected-p card)))
          (excali--deselect)
          (excali--select (excali--unit card))
          (excali--render))
        (when-let* ((menu (excali-context-menu--build hit))
                    (choice (x-popup-menu event menu)))
          (excali-context-menu--dispatch choice scene-xy))))))

(provide 'excali-context-menu)
;;; excali-context-menu.el ends here
