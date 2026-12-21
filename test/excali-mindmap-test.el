;;; excali-mindmap-test.el --- Tests for excali-mindmap  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'excali)
(require 'excali-mindmap)

(defmacro excali-mindmap-test--with-scene (&rest body)
  "Run BODY in a temporary headless Excali scene buffer."
  `(with-temp-buffer
     (setq-local excali--elements nil
                 excali--selection nil
                 excali--native-cache (make-hash-table :test #'eq :weakness 'key)
                 excali--canvas-size nil
                 excali--pixel-scale 1.0
                 excali--zoom 1.0
                 excali--scroll-x 0.0
                 excali--scroll-y 0.0
                 excali--flowchart-pending nil
                 excali--history-hold nil)
     (cl-letf (((symbol-function 'excali--render) #'ignore)
               ((symbol-function 'excali--commit) #'ignore))
       ,@body)))

(defun excali-mindmap-test--make-node (x y &optional w h)
  "Create and append a rectangle node at X, Y."
  (let ((node (excali--make-element
               "rectangle" (float x) (float y)
               (cons 'width (float (or w 160)))
               (cons 'height (float (or h 60))))))
    (setq excali--elements (append excali--elements (list node)))
    node))

(defun excali-mindmap-test--boxes-overlap-p (a b)
  "Return non-nil if AABBs A and B overlap strictly."
  (and (< (aref a 0) (aref b 2))
       (> (aref a 2) (aref b 0))
       (< (aref a 1) (aref b 3))
       (> (aref a 3) (aref b 1))))

(ert-deftest excali-mindmap-clockwise-children-no-overlap ()
  (excali-mindmap-test--with-scene
   (let ((root (excali-mindmap-test--make-node 400 300))
         children dirs)
     (dotimes (_ 4)
       (excali--deselect)
       (excali--select (list root))
       (let ((child (excali-mindmap-add-child nil t)))
         (should child)
         (should (equal excali--selection (list child)))
         (push (excali-mindmap--direction-between root child) dirs)
         (push child children)))
     (should (equal (nreverse dirs) '(right down left up)))
     ;; Verify no pair of nodes overlaps.
     (let ((all (cons root children)))
       (cl-loop for (a . rest) on all
                do (dolist (b rest)
                     (should-not (excali-mindmap-test--boxes-overlap-p
                                  (excali--aabb-for-element a)
                                  (excali--aabb-for-element b)))))))))

(ert-deftest excali-mindmap-sibling-shares-parent ()
  (excali-mindmap-test--with-scene
   (let ((root (excali-mindmap-test--make-node 200 200)))
     (excali--select (list root))
     (let ((c1 (excali-mindmap-add-child 'right t)))
       (should (equal (car (excali-mindmap--incoming c1)) root))
       (excali--deselect)
       (excali--select (list c1))
       (let ((c2 (excali-mindmap-add-sibling t)))
         (should (equal (car (excali-mindmap--incoming c2)) root))
         (should (= (length (excali-mindmap--outgoing root)) 2))
         (should-not (excali-mindmap-test--boxes-overlap-p
                      (excali--aabb-for-element c1)
                      (excali--aabb-for-element c2))))))))

(ert-deftest excali-mindmap-cancel-empty-child-cleans-up ()
  (excali-mindmap-test--with-scene
   (let ((root (excali-mindmap-test--make-node 100 100)))
     (excali--select (list root))
     (cl-letf (((symbol-function 'excali--edit-container-text) #'ignore))
       (excali-mindmap-add-child 'right nil))
     (should (= (length (seq-filter #'excali--flowchart-node-p excali--elements)) 1))
     (should (= (length (seq-filter #'excali--elbow-p excali--elements)) 0))
     (should (equal excali--selection (list root))))))

(ert-deftest excali-mindmap-tidy-separates-overlapping-children ()
  (excali-mindmap-test--with-scene
   (let ((root (excali-mindmap-test--make-node 100 200)))
     (excali--select (list root))
     (let ((c1 (excali-mindmap-add-child 'right t)))
       (excali--deselect)
       (excali--select (list root))
       (let ((c2 (excali-mindmap-add-child 'right t)))
         ;; Force overlap before tidy.
         (excali--put c2 'x (excali--el-x c1))
         (excali--put c2 'y (excali--el-y c1))
         (excali--deselect)
         (excali--select (list root))
         (excali-mindmap-tidy)
         (should-not (excali-mindmap-test--boxes-overlap-p
                      (excali--aabb-for-element c1)
                      (excali--aabb-for-element c2))))))))

(ert-deftest excali-mindmap-fold-and-unfold-subtree ()
  (excali-mindmap-test--with-scene
   (let ((root (excali-mindmap-test--make-node 100 200)))
     (excali--select (list root))
     (let ((c1 (excali-mindmap-add-child 'right t)))
       (excali--deselect)
       (excali--select (list c1))
       (excali-mindmap-add-child 'right t)
       ;; Initially 3 live nodes (root, c1, c2).
       (should (= (length (seq-filter #'excali--flowchart-node-p (excali--live-elements))) 3))
       ;; Fold root.
       (excali--deselect)
       (excali--select (list root))
       (excali-mindmap-toggle-fold)
       (should (= (excali-mindmap--folded-count root) 2))
       (should (= (length (seq-filter #'excali--flowchart-node-p (excali--live-elements))) 1))
       ;; Unfold root.
       (excali-mindmap-toggle-fold)
       (should-not (excali-mindmap--folded-count root))
       (should (= (length (seq-filter #'excali--flowchart-node-p (excali--live-elements))) 3))))))

(ert-deftest excali-mindmap-edge-handles-hit-and-connect ()
  (excali-mindmap-test--with-scene
   (let ((a (excali-mindmap-test--make-node 100 100 160 60))
         (b (excali-mindmap-test--make-node 400 100 160 60)))
     (excali--select (list a))
     (let ((handles (excali-mindmap--edge-handles a)))
       (should (equal (mapcar #'car handles) '(right down left up)))
       (dolist (h handles)
         (pcase-let ((`(,dir ,x ,y ,w ,hh) h))
           (should (eq (excali-mindmap--edge-handle-at
                        (cons (+ x (/ w 2.0)) (+ y (/ hh 2.0))))
                       dir)))))
     (let ((arrow (excali-mindmap-connect-nodes a b 'right)))
       (should (excali--elbow-p arrow))
       (should (equal (excali--binding-element-id arrow 'start) (excali--get a 'id)))
       (should (equal (excali--binding-element-id arrow 'end) (excali--get b 'id)))))))

(ert-deftest excali-mindmap-selected-node-tolerates-grouped-label ()
  (excali-mindmap-test--with-scene
   (let* ((shape (excali-mindmap-test--make-node 100 100 160 60))
          (label (excali--make-text-element 120 120 "Grouped")))
     (setq excali--elements (append excali--elements (list label)))
     (excali--select (list shape label))
     (should-not (excali--flowchart-selected-node))
     (should (eq (excali-mindmap--selected-node) shape)))))

(provide 'excali-mindmap-test)
;;; excali-mindmap-test.el ends here
