; Vlasiator common-lisp interface
;
; Vlasiator is a high-performance, open-source, parallelized, and	resource-heavy
; plasma simulation code focussing on near-earth space plasmas.

(defpackage :clasiator
  (:use :common-lisp :cffi :xmls :mmap :array-operations)
  (:export #:vlsv-file))

; (ql:quickload "xmls")
; (ql:quickload "mmap")
; (ql:quickload "cffi")
; (ql:quickload "lla")
; (ql:quickload "lparallel")
; (ql:quickload "array-operations")

(defclass vlsv-file ()
  ((filename :initarg :filename :accessor filename)
   (file-size :initarg :file-size :accessor file-size)
   (mapping :initarg :mapping :accessor mapping)
   (xml :initarg :xml :accessor xml)))

(defun get-big-endian-uint64 (starting-addr offset)
  "Parse a big-endian uint64 value from memory consistently into a lisp integer"
  (loop for i from 0 to 7
        sum (* (cffi:mem-aref starting-addr :uint8 (+ offset i))
               (ash 1 (* i 8)))))
              
(defun vlsv-footer-offset (starting-addr)
  "Get the file offset of the XML footer string from a mmapped vlsv file"
  (get-big-endian-uint64 starting-addr 8))

(defun vlsv-extract-xml (starting-addr file-size)
  "Extract the XML footer string from a mmapped vlsv file"
  (let (
        (offset (vlsv-footer-offset starting-addr)))
    (cffi:foreign-string-to-lisp starting-addr :offset offset :count (- file-size offset) :encoding :ascii)))

(defun open-vlsv (filename)
  (multiple-value-bind (ptr fd size) (mmap:mmap filename)
    (make-instance 'vlsv-file 
                   :filename filename
                   :mapping ptr 
                   :file-size size
                   :xml (xmls:parse (vlsv-extract-xml ptr size)))))


(defmacro vlsv-attribute-parser (entry attribname)
  `(loop for attribute in (xmls:node-attrs ,entry)
       if (string= (first attribute) ,attribname)
       return (second attribute)))
  
(defun dataset-mesh (entry)
  (vlsv-attribute-parser entry "mesh"))

(defun dataset-name (entry)
  (vlsv-attribute-parser entry "name"))

(defun dataset-arraysize (entry)
  (parse-integer (vlsv-attribute-parser entry "arraysize")))

(defun dataset-vectorsize (entry)
  (parse-integer (vlsv-attribute-parser entry "vectorsize")))

(defun dataset-datatype (entry)
  (let ((datatype-string (vlsv-attribute-parser entry "datatype")))
    (cond
      ((string-equal datatype-string "float") (return-from dataset-datatype :double))
      ((string-equal datatype-string "uint") (return-from dataset-datatype :uint64))
      ((string-equal datatype-string "int") (return-from dataset-datatype  :int64)))
    (format t "Unknown datatype: ~S" datatype-string)
    (return-from dataset-datatype nil)))

(defmethod find-dataset ((vlsv vlsv-file) ds-name)
   "Find the XML node for the dataset with the given name"
   (loop for entry in (xmls:node-children (xml vlsv))
       if (and
            (string= (xmls:node-name entry) "VARIABLE")
            (string= (dataset-name entry) ds-name))
       return entry))

(defmethod find-parameter ((vlsv vlsv-file) parameter-name)
  "Find the XML defining the given parameter"
  (loop for entry in (xmls:node-children (xml vlsv))
       if (and
            (string= (xmls:node-name entry) "PARAMETER")
            (string= (dataset-name entry) parameter-name))
       return entry))

(defmethod find-dataset ((vlsv vlsv-file) ds-name))

(defmethod get-dataset-pointer ((vlsv vlsv-file) ds-name)
  "Get the memory-mapped data pointer to the dataset with the given name"
  (let* ((xmlnode (find-dataset vlsv ds-name))
         (offset (parse-integer (first (xmls:node-children xmlnode)))))
      (cffi:inc-pointer (mapping vlsv) offset)))

(defmethod read-parameter (vlsv vlsv0file) parameter-name
  (let* ((xmlnode (find-parameter vlsv parameter-name))
         (datapointer (get-dataset-pointer vlsv parameter-name))
         (parameter-vector (make-array 3 :element-type :uint64)))
     (loop for i from 0 below 3
         do (setf (aref parameter-vector i) (cffi:mem-aref datapointer :uint64 i)))
     (return-from read-parameter parameter-vector)))

(defmethod read-dataset ((vlsv vlsv-file) ds-name)
  (let* ((xmlnode (find-dataset vlsv ds-name))
         (arraysize (dataset-arraysize xmlnode))
         (vectorsize (dataset-vectorsize xmlnode))
         (datapointer (get-dataset-pointer vlsv ds-name))
         (datatype (dataset-datatype xmlnode))
         (flat-array (make-array (* arraysize vectorsize) :element-type datatype)))

     ; Extract into flat temporary array
     ; TODO: This should be vectorized, parallelized or otherwise optimized
     (loop for i from 0 below (* arraysize vectorsize)
         do (setf (aref flat-array i) (cffi:mem-aref datapointer datatype i)))
     (return-from read-dataset flat-array)))

(defmethod read-vlasov-grid-dataset ((vlsv vlsv-file) ds-name)
  (let* ((xmlnode (find-dataset vlsv ds-name))
         (arraysize (dataset-arraysize xmlnode))
         (vectorsize (dataset-vectorsize xmlnode))
         (flat-array (read-dataset vlsv-file ds-name)))
     ; If this is a vector variable: create a displaced array with the vector dimension
     (if (> vectorsize 1)
        (return-from read-vlasov-grid-dataset (make-array (list arraysize vectorsize) :displaced-to flat-array))
        (return-from read-vlasov-grid-dataset flat-array))))

(defmethod get-fsgrid-decomposition ((vlsv vlsv-file))
     (let* ((num-ranks (read-parameter vlsv "numWritingRanks"))
            (fsgrid-cell-size (read-mesh-bbox vlsv "fsgrid")))))

;(defmethod read-fsgrid-variable ((vlsv vlsv-file) ds-name)
;  (let* ((dataset (read-dataset vlsv ds-name))
;         (arraysize (vector))
;         (vectorsize (dataset-vectorsize xmlnode)))
;      (lla:reshape)))
; -------- Testing code below --------

;(defparameter filename #p"/tmp/test.vlsv")
;(setf lparallel:*kernel*
;      (lparallel:make-kernel 4 :name "vlsv-kernel"))
;
;(let ((dataset (read-dataset (open-vlsv filename) "fg_b")))
;  (format t "Read 'fg_b' from ~S.~%" (file-namestring filename))
;  (format t "Example data from cell 1234: [~E ~E ~E]~%" (aref dataset 1234 0) (aref dataset 1234 1) (aref dataset 1234 2))
;  (format t "Or then, as a subarray: ~E~%" (aops:sub dataset 1234)))
;  ;(aref (aops:split dataset 1) 1234))
;  ;(loop for e in dataset
;  ;     maximize (+ (aref e 0)
;  ;                 (aref e 1)
;  ;                 (aref e 2))
;  ;     into max
;  ;     finally (return max)))
