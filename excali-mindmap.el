;;; excali-mindmap.el --- Freeplane-style mindmap editing for Excali  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yibie, nhannht
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Fast keyboard mindmap editing built on top of `excali-flowchart'.
;;
;; - `excali-mindmap-tab-dwim' (TAB): when one flowchart node is selected,
;;   spawn a connected child node in the next clockwise non-overlapping
;;   direction, jump selection to it, and open text editing immediately.
;;   Otherwise fall back to `excali-convert-type'.
;; - `excali-mindmap-add-sibling' (S-RET): spawn a sibling node under the
;;   same parent and open text editing immediately.
;; - `excali-mindmap-tidy' (C-c C-t): recursively re-layout the mindmap
;;   tree rooted at the selected node so siblings never overlap.

;;; Code:

(require 'excali-core)
(require 'excali-select)
(require 'excali-binding)
(require 'excali-elbow)
(require 'excali-flowchart)
(require 'excali-history)

(declare-function excali-convert-type "excali-actions")
(declare-function excali-convert-type-backward "excali-actions")
(declare-function excali--edit-container-text "excali-edit")
(declare-function excali--bound-text-of "excali-text")
(declare-function excali--set-text "excali-text")
(declare-function excali--remove-bound-element "excali-binding")
(declare-function excali--ov "excali-handles")
(declare-function excali--selection-color "excali-handles")
(declare-function excali--hit "excali-hit")
(declare-function excali--event-scene-xy "excali-view")

(defconst excali-mindmap--directions '(right down left up)
  "Clockwise order of directions for spawning mindmap children.")

(defconst excali-mindmap--tidy-gap-x 90.0
  "Horizontal spacing between parent and child columns in tidy layout.")

(defconst excali-mindmap--tidy-gap-y 36.0
  "Vertical spacing between sibling subtrees in tidy layout.")

(defun excali-mindmap--center (element)
  "Return (CX . CY) center coordinates of ELEMENT."
  (cons (+ (excali--el-x element) (/ (excali--el-w element) 2.0))
        (+ (excali--el-y element) (/ (excali--el-h element) 2.0))))

(defun excali-mindmap--direction-between (from to)
  "Return cardinal direction (`right', `down', `left', `up') from FROM to TO."
  (pcase-let* ((`(,fx . ,fy) (excali-mindmap--center from))
               (`(,tx . ,ty) (excali-mindmap--center to))
               (dx (- tx fx))
               (dy (- ty fy)))
    (if (>= (abs dx) (abs dy))
        (if (>= dx 0) 'right 'left)
      (if (>= dy 0) 'down 'up))))

(defun excali-mindmap--opposite (direction)
  "Return the opposite cardinal direction of DIRECTION."
  (pcase direction
    ('right 'left)
    ('left 'right)
    ('down 'up)
    ('up 'down)))

(defun excali-mindmap--outgoing (node)
  "Return list of (CHILD . ARROW) for live flowchart nodes linked out of NODE."
  (let ((node-id (excali--get node 'id))
        result)
    (dolist (arrow (excali--live-elements))
      (when (and (excali--elbow-p arrow)
                 (equal (excali--binding-element-id arrow 'start) node-id))
        (when-let* ((end-id (excali--binding-element-id arrow 'end))
                    (child (excali--live-element-by-id end-id))
                    ((excali--flowchart-node-p child)))
          (push (cons child arrow) result))))
    (nreverse result)))

(defun excali-mindmap--incoming (node)
  "Return (PARENT . ARROW) for the first live parent pointing to NODE, or nil."
  (let ((node-id (excali--get node 'id)))
    (cl-loop for arrow in (excali--live-elements)
             when (and (excali--elbow-p arrow)
                       (equal (excali--binding-element-id arrow 'end) node-id))
             for start-id = (excali--binding-element-id arrow 'start)
             for parent = (and start-id (excali--live-element-by-id start-id))
             when (and parent (excali--flowchart-node-p parent))
             return (cons parent arrow))))

(defun excali-mindmap--next-clockwise-direction (node)
  "Choose the next clockwise direction around NODE with fewest existing children.
Avoids doubling back toward NODE's parent when other directions are free."
  (let* ((children (mapcar #'car (excali-mindmap--outgoing node)))
         (incoming (excali-mindmap--incoming node))
         (parent-dir (and incoming
                          (excali-mindmap--direction-between node (car incoming))))
         (counts (mapcar (lambda (d) (cons d 0)) excali-mindmap--directions))
         (start-dir (cond
                     (children
                      (let* ((last-dir (excali-mindmap--direction-between node (car (last children))))
                             (idx (cl-position last-dir excali-mindmap--directions)))
                        (nth (mod (1+ (or idx 0)) 4) excali-mindmap--directions)))
                     (incoming
                      (excali-mindmap--direction-between (car incoming) node))
                     (t 'right))))
    (dolist (child children)
      (let ((d (excali-mindmap--direction-between node child)))
        (cl-incf (cdr (assq d counts)))))
    (let* ((start-idx (or (cl-position start-dir excali-mindmap--directions) 0))
           (ordered (cl-loop for i below 4
                             collect (nth (mod (+ start-idx i) 4)
                                          excali-mindmap--directions)))
           (preferred (or (seq-remove (lambda (d) (eq d parent-dir)) ordered)
                          ordered)))
      (car (sort (copy-sequence preferred)
                 (lambda (a b)
                   (< (cdr (assq a counts)) (cdr (assq b counts)))))))))

(defun excali-mindmap--obstacles-except (exclude-node)
  "Return AABBs of all live flowchart nodes except EXCLUDE-NODE."
  (delq nil
        (mapcar (lambda (el)
                  (and (not (eq el exclude-node))
                       (excali--flowchart-node-p el)
                       (excali--aabb-for-element el)))
                (excali--live-elements))))

(defun excali-mindmap--place-child (parent direction)
  "Return non-overlapping (X . Y) for a new child of PARENT in DIRECTION."
  (let* ((obstacles (excali-mindmap--obstacles-except parent))
         (placed (excali--flowchart-place parent direction 1 obstacles nil)))
    (caar placed)))

(defun excali-mindmap--remove-node-and-arrow (parent child arrow)
  "Remove a cancelled blank CHILD node and its connecting ARROW from PARENT."
  (excali--remove-bound-element parent arrow)
  (excali--remove-bound-element child arrow)
  (setq excali--elements
        (seq-remove (lambda (el) (or (eq el child) (eq el arrow)))
                    excali--elements)))

(defun excali-mindmap--selected-node ()
  "Return the selected flowchart node, tolerating grouped label text."
  (or (excali--flowchart-selected-node)
      (let* ((non-bound (seq-remove #'excali--bound-text-p excali--selection))
             (nodes (seq-filter #'excali--flowchart-node-p non-bound))
             (others (seq-remove #'excali--flowchart-node-p non-bound)))
        (and (= (length nodes) 1)
             (seq-every-p (lambda (e) (equal (excali--get e 'type) "text")) others)
             (car nodes)))))

;;;###autoload
(defun excali-mindmap-add-child (&optional direction no-edit)
  "Create a child node connected to the selected flowchart node.
DIRECTION defaults to the next clockwise non-overlapping direction.
Unless NO-EDIT is non-nil, immediately open text editing on the child;
cancelling with empty text removes the empty child and its arrow."
  (interactive)
  (when excali--flowchart-pending
    (excali--flowchart-commit))
  (let ((parent (excali-mindmap--selected-node)))
    (unless parent
      (user-error "Select one flowchart node first"))
    (let* ((dir (or direction (excali-mindmap--next-clockwise-direction parent)))
           (pos (excali-mindmap--place-child parent dir))
           (child (excali--flowchart-clone parent (car pos) (cdr pos))))
      (setq excali--elements (append excali--elements (list child)))
      (let ((arrow (excali--flowchart-arrow parent child dir)))
        (setq excali--elements (append excali--elements (list arrow)))
        (excali--deselect)
        (excali--select (list child))
        (excali--scroll-into-view (excali--element-box child))
        (excali--commit)
        (excali--render)
        (unless no-edit
          (excali--edit-container-text child)
          (unless (excali--bound-text-of child)
            (excali-mindmap--remove-node-and-arrow parent child arrow)
            (excali--deselect)
            (excali--select (list parent))
            (excali--commit)
            (excali--render)))
        child))))

;;;###autoload
(defun excali-mindmap-add-sibling (&optional no-edit)
  "Create a sibling node under the selected node's parent.
If the selected node has no parent, create a child instead.
Unless NO-EDIT is non-nil, open text editing on the new node."
  (interactive)
  (let ((node (excali-mindmap--selected-node)))
    (unless node
      (user-error "Select one flowchart node first"))
    (if-let* ((incoming (excali-mindmap--incoming node))
              (parent (car incoming))
              (dir (excali-mindmap--direction-between parent node)))
        (progn
          (excali--deselect)
          (excali--select (list parent))
          (excali-mindmap-add-child dir no-edit))
      (excali-mindmap-add-child nil no-edit))))

;;;###autoload
(defun excali-mindmap-tab-dwim ()
  "Add a clockwise mindmap child when one node is selected, else convert type."
  (interactive)
  (if (excali-mindmap--selected-node)
      (excali-mindmap-add-child)
    (excali-convert-type)))

(defun excali-mindmap--root (node)
  "Walk incoming arrows from NODE to find the mindmap root."
  (let ((current node)
        (visited (list (excali--get node 'id))))
    (while-let ((incoming (excali-mindmap--incoming current))
                (parent (car incoming))
                (pid (excali--get parent 'id))
                ((not (member pid visited))))
      (push pid visited)
      (setq current parent))
    current))

(defun excali-mindmap--collect-tree-arrows (node visited)
  "Collect all outgoing arrows reachable from NODE using VISITED hash table."
  (puthash (excali--get node 'id) t visited)
  (let (arrows)
    (pcase-dolist (`(,child . ,arrow) (excali-mindmap--outgoing node))
      (unless (gethash (excali--get child 'id) visited)
        (push arrow arrows)
        (setq arrows (nconc arrows (excali-mindmap--collect-tree-arrows child visited)))))
    arrows))

(defun excali-mindmap--move-node-to (node x y)
  "Move NODE and any bound label so NODE's top-left corner sits at X, Y."
  (let ((dx (- x (excali--el-x node)))
        (dy (- y (excali--el-y node))))
    (when (or (> (abs dx) 0.01) (> (abs dy) 0.01))
      (excali--put node 'x (float x))
      (excali--put node 'y (float y))
      (excali--touch node)
      (when-let* ((label (excali--bound-text-of node)))
        (excali--put label 'x (+ (excali--el-x label) dx))
        (excali--put label 'y (+ (excali--el-y label) dy))
        (excali--touch label)))))

(defun excali-mindmap--subtree-height (node visited)
  "Return total vertical height needed for NODE's subtree."
  (puthash (excali--get node 'id) t visited)
  (let ((children (seq-remove
                   (lambda (c) (gethash (excali--get c 'id) visited))
                   (mapcar #'car (excali-mindmap--outgoing node)))))
    (if (null children)
        (excali--el-h node)
      (max (excali--el-h node)
           (+ (cl-loop for c in children
                       sum (excali-mindmap--subtree-height c visited))
              (* (1- (length children)) excali-mindmap--tidy-gap-y))))))

(defun excali-mindmap--layout-branch (node side-sign x top-y visited)
  "Place NODE and descendants at X, TOP-Y on SIDE-SIGN (+1 right, -1 left)."
  (puthash (excali--get node 'id) t visited)
  (let* ((h (excali--el-h node))
         (w (excali--el-w node))
         (children (seq-remove
                    (lambda (c) (gethash (excali--get c 'id) visited))
                    (mapcar #'car (excali-mindmap--outgoing node))))
         (sub-h (let ((ht (make-hash-table :test #'equal)))
                  (excali-mindmap--subtree-height node ht))))
    (excali-mindmap--move-node-to node x (+ top-y (/ (- sub-h h) 2.0)))
    (when children
      (let ((child-y top-y))
        (dolist (child children)
          (let* ((cw (excali--el-w child))
                 (ch (let ((ht (make-hash-table :test #'equal)))
                       (excali-mindmap--subtree-height child ht)))
                 (child-x (if (> side-sign 0)
                              (+ x w excali-mindmap--tidy-gap-x)
                            (- x excali-mindmap--tidy-gap-x cw))))
            (excali-mindmap--layout-branch child side-sign child-x child-y visited)
            (setq child-y (+ child-y ch excali-mindmap--tidy-gap-y))))))))

;;;###autoload
(defun excali-mindmap-tidy ()
  "Re-layout the mindmap tree rooted at the selected node without overlap."
  (interactive)
  (let ((node (excali-mindmap--selected-node)))
    (unless node
      (user-error "Select one flowchart node first"))
    (let* ((root (excali-mindmap--root node))
           (rx (excali--el-x root))
           (ry (excali--el-y root))
           (rw (excali--el-w root))
           (rh (excali--el-h root))
           (children (mapcar #'car (excali-mindmap--outgoing root)))
           (right-children (seq-filter (lambda (c)
                                         (memq (excali-mindmap--direction-between root c)
                                               '(right down)))
                                       children))
           (left-children (seq-remove (lambda (c) (memq c right-children)) children))
           (visited (make-hash-table :test #'equal)))
      (puthash (excali--get root 'id) t visited)
      (when right-children
        (let* ((total-h (+ (cl-loop for c in right-children
                                    sum (let ((ht (make-hash-table :test #'equal)))
                                          (excali-mindmap--subtree-height c ht)))
                           (* (1- (length right-children)) excali-mindmap--tidy-gap-y)))
               (cy (+ ry (/ (- rh total-h) 2.0))))
          (dolist (child right-children)
            (let ((ch (let ((ht (make-hash-table :test #'equal)))
                        (excali-mindmap--subtree-height child ht))))
              (excali-mindmap--layout-branch
               child 1 (+ rx rw excali-mindmap--tidy-gap-x) cy visited)
              (setq cy (+ cy ch excali-mindmap--tidy-gap-y))))))
      (when left-children
        (let* ((total-h (+ (cl-loop for c in left-children
                                    sum (let ((ht (make-hash-table :test #'equal)))
                                          (excali-mindmap--subtree-height c ht)))
                           (* (1- (length left-children)) excali-mindmap--tidy-gap-y)))
               (cy (+ ry (/ (- rh total-h) 2.0))))
          (dolist (child left-children)
            (let ((ch (let ((ht (make-hash-table :test #'equal)))
                        (excali-mindmap--subtree-height child ht))))
              (excali-mindmap--layout-branch
               child -1 (- rx excali-mindmap--tidy-gap-x (excali--el-w child)) cy visited)
              (setq cy (+ cy ch excali-mindmap--tidy-gap-y))))))
      (dolist (arrow (excali-mindmap--collect-tree-arrows
                      root (make-hash-table :test #'equal)))
        (excali--elbow-route-fresh arrow))
      (excali--commit)
      (excali--render))))

(defun excali-mindmap--folded-count (node)
  "Return folded descendant count on NODE, or nil if expanded."
  (alist-get 'excaliMindmapFolded (excali--get node 'customData)))

(defun excali-mindmap--set-fold-badge (node count)
  "Update or strip the `[▸ N]' fold badge on NODE's bound label."
  (when-let* ((label (excali--bound-text-of node))
              (raw (or (excali--get label 'originalText)
                       (excali--get label 'text) ""))
              (base (replace-regexp-in-string " \\[▸ [0-9]+\\]\\'" "" raw)))
    (excali--set-text label (if (and (integerp count) (> count 0))
                                (format "%s [▸ %d]" base count)
                              base))))

(defun excali-mindmap--collect-descendants (node visited)
  "Collect (NODES . ARROWS) for all live descendants reachable from NODE."
  (puthash (excali--get node 'id) t visited)
  (let (nodes arrows)
    (pcase-dolist (`(,child . ,arrow) (excali-mindmap--outgoing node))
      (let ((cid (excali--get child 'id)))
        (unless (gethash cid visited)
          (push arrow arrows)
          (push child nodes)
          (when-let* ((label (excali--bound-text-of child)))
            (push label nodes))
          (pcase-let ((`(,sub-nodes . ,sub-arrows)
                       (excali-mindmap--collect-descendants child visited)))
            (setq nodes (nconc nodes sub-nodes)
                  arrows (nconc arrows sub-arrows))))))
    (cons nodes arrows)))

;;;###autoload
(defun excali-mindmap-toggle-fold ()
  "Fold or unfold the selected node's descendant subtree."
  (interactive)
  (let ((node (excali-mindmap--selected-node)))
    (unless node
      (user-error "Select one flowchart node first"))
    (let ((node-id (excali--get node 'id))
          (data (copy-tree (excali--get node 'customData) t)))
      (if (excali-mindmap--folded-count node)
          ;; Unfold everything directly hidden by this node.
          (progn
            (dolist (el excali--elements)
              (let ((edata (copy-tree (excali--get el 'customData) t)))
                (when (equal (alist-get 'excaliMindmapFoldedBy edata) node-id)
                  (setq edata (assq-delete-all 'excaliMindmapFoldedBy edata))
                  (excali--put el 'customData edata)
                  (excali--put el 'isDeleted nil)
                  (excali--touch el))))
            (setq data (assq-delete-all 'excaliMindmapFolded data))
            (excali--put node 'customData data)
            (excali-mindmap--set-fold-badge node nil)
            (excali--touch node)
            (excali--commit)
            (excali--render))
        ;; Fold all live descendants under this node.
        (pcase-let* ((`(,nodes . ,arrows)
                      (excali-mindmap--collect-descendants
                       node (make-hash-table :test #'equal)))
                     (node-count (length (seq-filter #'excali--flowchart-node-p nodes))))
          (when (= node-count 0)
            (user-error "Selected node has no children to fold"))
          (dolist (el (append nodes arrows))
            (let ((edata (copy-tree (excali--get el 'customData) t)))
              (setf (alist-get 'excaliMindmapFoldedBy edata) node-id)
              (excali--put el 'customData edata)
              (excali--put el 'isDeleted t)
              (excali--touch el)))
          (setf (alist-get 'excaliMindmapFolded data) node-count)
          (excali--put node 'customData data)
          (excali-mindmap--set-fold-badge node node-count)
          (excali--touch node)
          (excali--commit)
          (excali--render))))))

(defun excali-mindmap--edge-handles (node)
  "Return quick-connect edge handles for NODE as (DIR X Y W H) in scene units."
  (let* ((z (max 0.1 excali--zoom))
         (size (/ 10.0 z))
         (half (/ size 2.0))
         (gap (/ 18.0 z))
         (up-gap (/ 40.0 z))
         (x1 (excali--el-x node))
         (y1 (excali--el-y node))
         (x2 (+ x1 (excali--el-w node)))
         (y2 (+ y1 (excali--el-h node)))
         (cx (/ (+ x1 x2) 2.0))
         (cy (/ (+ y1 y2) 2.0)))
    (list (list 'right (- (+ x2 gap) half) (- cy half) size size)
          (list 'down (- cx half) (- (+ y2 gap) half) size size)
          (list 'left (- (- x1 gap) half) (- cy half) size size)
          (list 'up (- cx half) (- (- y1 up-gap) half) size size))))

(defun excali-mindmap--edge-handle-overlays ()
  "Return overlay circles for quick-connect handles on the selected node."
  (when-let* ((node (excali-mindmap--selected-node)))
    (mapcar (lambda (h)
              (pcase-let ((`(,_ ,x ,y ,w ,hh) h))
                (excali--ov "ov-circle" x y w hh
                            :stroke (excali--selection-color)
                            :fill "#eef0ff"
                            :width 1.5)))
            (excali-mindmap--edge-handles node))))

(defun excali-mindmap--edge-handle-at (scene-xy)
  "Return the direction of the edge handle under SCENE-XY, or nil."
  (when-let* ((node (excali-mindmap--selected-node))
              (pad (/ 4.0 (max 0.1 excali--zoom)))
              (px (car scene-xy))
              (py (cdr scene-xy)))
    (cl-loop for (dir x y w h) in (excali-mindmap--edge-handles node)
             when (and (<= (- x pad) px (+ x w pad))
                       (<= (- y pad) py (+ y h pad)))
             return dir)))

(defun excali-mindmap-connect-nodes (source target &optional direction)
  "Connect flowchart nodes SOURCE and TARGET with a bound elbow arrow."
  (let* ((dir (or direction (excali-mindmap--direction-between source target)))
         (arrow (excali--flowchart-arrow source target dir)))
    (setq excali--elements (append excali--elements (list arrow)))
    (excali--deselect)
    (excali--select (list arrow))
    (excali--commit)
    (excali--render)
    arrow))

(defun excali-mindmap--edge-handle-mouse-down (_event start)
  "Handle click (spawn child) or drag (connect arrow) on an edge handle.
Return non-nil if START hit a quick-connect handle."
  (when-let* ((source (excali-mindmap--selected-node))
              (dir (excali-mindmap--edge-handle-at start)))
    (let ((last-xy start)
          (dragged nil)
          (thresh (/ 6.0 (max 0.1 excali--zoom))))
      (catch 'done
        (while t
          (let ((ev (read-event)))
            (cond
             ((mouse-movement-p ev)
              (when-let* ((xy (excali--event-scene-xy ev)))
                (setq last-xy xy)
                (when (or (> (abs (- (car xy) (car start))) thresh)
                          (> (abs (- (cdr xy) (cdr start))) thresh))
                  (setq dragged t))))
             ((and (eq (event-basic-type ev) 'mouse-1)
                   (not (memq 'down (event-modifiers ev))))
              (when-let* ((xy (excali--event-scene-xy ev)))
                (setq last-xy xy))
              (throw 'done nil))
             (t
              (push ev unread-command-events)
              (throw 'done nil))))))
      (if (not dragged)
          (excali-mindmap-add-child dir)
        (let* ((hit (excali--hit last-xy))
               (target (and hit (if (equal (excali--get hit 'type) "text")
                                    (excali--container-of hit)
                                  hit))))
          (when (and target
                     (not (eq target source))
                     (excali--flowchart-node-p target))
            (excali-mindmap-connect-nodes source target dir)))))
    t))

;;;###autoload
(defun excali-mindmap-backtab-dwim ()
  "Toggle subtree fold on a branch node, else convert type backward."
  (interactive)
  (let ((node (excali-mindmap--selected-node)))
    (if (and node (or (excali-mindmap--folded-count node)
                      (excali-mindmap--outgoing node)))
        (excali-mindmap-toggle-fold)
      (excali-convert-type-backward))))

(provide 'excali-mindmap)
;;; excali-mindmap.el ends here
