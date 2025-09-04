(ql:quickload "xmls")
(ql:quickload "mmap")
(ql:quickload "cffi")
(ql:quickload "lla")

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


(defun dataset-mesh (entry)
  (loop for attribute in (xmls:node-attrs entry)
      if (string= (first attribute) "mesh")
      return (second attribute)))

(defun dataset-name (entry)
  (loop for attribute in (xmls:node-attrs entry)
      if (string= (first attribute) "name")
      return (second attribute)))

(defun dataset-arraysize (entry)
  (loop for attribute in (xmls:node-attrs entry)
      if (string= (first attribute) "arraysize")
      return (parse-integer (second attribute))))

(defmethod findDataset ((vlsv vlsv-file) ds-name)
   "Find the XML node for the dataset with the given name"
   (loop for entry in (xmls:node-children (xml (open-vlsv filename)))
       if (and
            (string= (xmls:node-name entry) "VARIABLE")
            (string= (dataset-name entry) ds-name))
       return entry))

(defmethod getDatasetPointer ((vlsv vlsv-file) ds-name)
  "Get the memory-mapped data pointer to the dataset with the given name"
  (let* ((xmlnode (findDataset vlsv ds-name))
         (offset (parse-integer (first (xmls:node-children xmlnode)))))
      (cffi:inc-pointer (mapping vlsv) offset)))

(defmethod readDataset ((vlsv vlsv-file) ds-name)
  (let* ((xmlnode (findDataset vlsv ds-name))
         (arraysize (dataset-arraysize xmlnode)))
      (lla:create-array-from-memory (getDatasetPointer vlsv ds-name) 4 arraysize :int64)))
; -------- Testing code below --------

(defparameter filename #p"/tmp/bulk.0000088.vlsv")

(readDataset (open-vlsv filename) "CellID")


