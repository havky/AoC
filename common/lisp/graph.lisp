(defpackage :graph
  (:use :cl)
  (:export #:create-graph
           #:graph-p
           #:vertex-label
           #:vertex-index
           #:size
           #:degeneracy-ordering
           #:maximal-cliques
           #:maximum-clique
           #:triangles))
(in-package :graph)

(defstruct graph
  vertices
  edges
  adjacency-matrix)

(defun vertex-label (graph index)
  "Convert vertex index to vertex label.
   INDEX may be a single index or a list of indices."
  (if (listp index)
      (mapcar (lambda (i) (aref (graph-vertices graph) i)) index)
      (aref (graph-vertices graph) index)))

(defun vertex-index (graph vertex)
  "Convert vertex label to vertex index.
   INDEX may be a single index or a list of indices."
  (if (listp vertex)
      (mapcar (lambda (v) (position v (graph-vertices graph) :test #'equal)) vertex)
      (position vertex (graph-vertices graph) :test #'equal)))

(defun size (graph)
  "Return the number of vertices in GRAPH."
  (array-dimension (graph-vertices graph) 0))

(defun create-graph (&key vertices edges)
  (loop for (a b) in edges
        do (pushnew a vertices :test #'equal)
        do (pushnew b vertices :test #'equal))
  (let ((graph (make-graph :vertices (coerce vertices 'vector) :edges edges)))
    (setf (graph-adjacency-matrix graph)
          (make-array (list (length vertices) (length vertices))
                      :initial-element nil))
    (loop for (a b) in edges
          for ai = (vertex-index graph a)
          for bi = (vertex-index graph b)
          do (setf (aref (graph-adjacency-matrix graph) ai bi) t)
          do (setf (aref (graph-adjacency-matrix graph) bi ai) t))
    graph))

(defun adjacent (graph a b)
  "Return T if vertices with indices A and B are adjacent."
  (aref (graph-adjacency-matrix graph) a b))

(defun neighbors (graph vertex &key (lower-bound 0))
  "Return all vertex indices adjacent to vertex with INDEX."
  (loop for v from lower-bound below (size graph)
        if (adjacent graph vertex v)
        collect v))

(defun degeneracy-ordering (graph)
  "Return the indices of vertices of GRAPH in degeneracy ordering.
   https://en.wikipedia.org/wiki/Degeneracy_(graph_theory)#Algorithms"
  (loop with vertex-degree = (loop with ht = (make-hash-table)
                                   for v from 0 below (size graph)
                                   do (setf (gethash v ht) (length (neighbors graph v)))
                                   finally (return ht))
        with degree-vertices = (loop with ar = (make-array (size graph)
                                                           :initial-element nil)
                                     for v being the hash-keys of vertex-degree
                                     using (hash-value d)
                                     do (push v (aref ar d))
                                     finally (return ar))
        repeat (size graph)
        for v = (pop (aref degree-vertices (position-if-not #'endp degree-vertices)))
        collect v into l
        do (loop for w in (set-difference (neighbors graph v) l :test #'equal)
                 for d = (gethash w vertex-degree)
                 do (setf (aref degree-vertices d)
                          (delete w (aref degree-vertices d) :test #'equal))
                 do (push w (aref degree-vertices (decf (gethash w vertex-degree)))))
        finally (return l)))

(defun bron-kerbosch (graph r p x)
  "https://en.wikipedia.org/wiki/Bron%E2%80%93Kerbosch_algorithm#With_pivoting"
  (if (and (endp p) (endp x))
      (list r)
      (loop with u = (or (first p) (first x))
            for v in (set-difference p (neighbors graph u))
            append (bron-kerbosch graph
                                  (adjoin v r)
                                  (intersection p (neighbors graph v))
                                  (intersection x (neighbors graph v)))
            do (setf p (remove v p))
            do (pushnew v x))))

(defun maximal-cliques (graph)
  "Return all sets of verticex indices that form maximal cliques.
   https://en.wikipedia.org/wiki/Bron%E2%80%93Kerbosch_algorithm#With_vertex_ordering"
  (loop with p = (loop for i from 0 below (size graph) collect i)
        with r = '()
        with x = '()
        for v in (degeneracy-ordering graph)
        append (bron-kerbosch graph
                              (list v)
                              (intersection p (neighbors graph v))
                              (intersection x (neighbors graph v)))
        do (setf p (remove v p))
        do (pushnew v x)))

(defun maximum-clique (graph)
  "Return the set of verticex indices that form a maximum clique."
  (let ((maximal-cliques (maximal-cliques graph)))
    (loop for clique in maximal-cliques
          for size = (length clique)
          for maximum-clique = clique then (if (> size maximum-size) clique maximum-clique)
          maximize size into maximum-size
          finally (return maximum-clique))))

(defun triangles (graph)
  "Return all sets of vertex indices that form triangles."
  (loop with triangles = '()
        for a from 0 below (size graph)
        for an = (neighbors graph a :lower-bound (1+ a))
        do (loop for b in an
                 for bn = (neighbors graph b :lower-bound (1+ b))
                 do (loop for c in (intersection an bn)
                          do (pushnew (list a b c) triangles :test #'equal)))
        finally (return triangles)))
