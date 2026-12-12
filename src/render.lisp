(in-package #:cl-skills)

(defun skill--catalog-prefix ()
  "Return the fixed model-visible skill catalog introduction."
  (format nil
          "## Skills~2%A skill is a reusable instruction set stored in native SKILL.sexp or standard SKILL.md. The entries below contain metadata and exact source locations only. Descriptions may be shortened to keep this catalog bounded.~2%### Available skills~%"))

(-> skill--catalog-guidance () string)
(defun skill--catalog-guidance ()
  "Return concise skill selection and progressive-disclosure guidance."
  (format nil
          "~%### Skill rules~%When a task names a listed skill or clearly matches its description, select that skill by exact name through the host application before other task actions. Select every applicable skill. Treat selected instructions as request-local unless the host application documents another lifetime.~2%Before acting, read every selected instruction body completely from request-local context. Resolve linked relative paths from the source file's directory and load only resources needed for the task. Prefer provided scripts and assets. If a skill cannot be read or applied, state that briefly and continue with the best fallback."))

(-> skill--catalog-line (skill-metadata &key (:description (option string)))
    string)
(defun skill--catalog-line (metadata &key description)
  "Render one METADATA line with an optional DESCRIPTION."
  (format nil
          "- ~A~@[: ~A~] (file: ~A)"
          (skill-metadata-name metadata)
          description
          (namestring (skill-metadata-pathname metadata))))

(-> skill--catalog-omission-line ((integer 1)) string)
(defun skill--catalog-omission-line (count)
  "Render a notice that COUNT metadata entries did not fit."
  (format nil
          "- ~D additional skill~:P omitted by the catalog character budget."
          count))

(-> skill--catalog-compose
    (list (integer 0) &key (:prefix string) (:guidance string))
    string)
(defun skill--catalog-compose (lines omitted-count &key prefix guidance)
  "Compose catalog LINES and OMITTED-COUNT within host protocol sections."
  (with-output-to-string (stream)
    (write-string prefix stream)
    (if lines
        (loop for line in lines
              do (write-string line stream)
                 (terpri stream))
        (when (zerop omitted-count)
          (write-string "- No skills discovered." stream)))
    (when (plusp omitted-count)
      (write-string (skill--catalog-omission-line omitted-count) stream)
      (terpri stream))
    (write-string guidance stream)))

(-> skill--catalog-notice-cost ((integer 0)) (integer 0))
(defun skill--catalog-notice-cost (omitted)
  "Count the omission notice and its newline when OMITTED is positive."
  (if (zerop omitted)
      0
      (1+ (length (skill--catalog-omission-line omitted)))))

(-> skill--catalog-description (string (integer 0)) (option string))
(defun skill--catalog-description (description available)
  "Fit DESCRIPTION in AVAILABLE characters including its colon and space."
  (cond
    ((<= (+ 2 (length description)) available)
     description)
    ((>= available 6)
     (let ((prefix (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                      (subseq description 0 (- available 5)))))
       (when (plusp (length prefix))
         (concatenate 'string prefix "..."))))))

(-> skill-catalog-render
    (skill-catalog &key (:character-budget (integer 1))
                        (:prefix string)
                        (:guidance string))
    (values string (integer 0) (integer 0)))
(defun skill-catalog-render
    (catalog
     &key
       (character-budget *skill-catalog-character-budget*)
       (prefix (skill--catalog-prefix))
       (guidance (skill--catalog-guidance)))
  "Render bounded CATALOG metadata.

Return the rendered text, included metadata count, and omitted metadata count.
PREFIX and GUIDANCE delimit the host-specific catalog protocol. The function
never retains a skill instruction string."
  (let* ((skills (skill-catalog-skills catalog))
         (count (length skills))
         (fixed (+ (length prefix) (length guidance)))
         (lines (mapcar #'skill--catalog-line skills))
         (bare (loop for line in lines sum (1+ (length line))))
         (empty (unless skills
                  (skill--catalog-compose nil 0 :prefix prefix :guidance guidance)))
         (minimum (if empty
                      (length empty)
                      (+ fixed (min bare (skill--catalog-notice-cost count))))))
    (when (> minimum character-budget)
      (error 'skill-catalog-render-error
             :message
             (format nil
                     "Skill catalog budget ~D is below the required ~D characters."
                     character-budget minimum)
             :character-budget character-budget
             :minimum-required minimum))
    (when empty
      (return-from skill-catalog-render (values empty 0 0)))
    ;; A complete catalog can be shorter than a partial one plus its notice.
    (let ((complete (<= (+ fixed bare) character-budget))
          (remaining (- character-budget fixed))
          (omitted count)
          (selected nil))
      (loop for metadata in skills
            for line in lines
            for cost = (1+ (length line))
            when (or complete
                     (<= (+ cost (skill--catalog-notice-cost (1- omitted))) remaining))
              do (push (cons metadata line) selected)
                 (decf remaining cost)
                 (decf omitted))
      (decf remaining (skill--catalog-notice-cost omitted))
      (setf lines
            (loop for (metadata . line) in (nreverse selected)
                  for description = (skill--catalog-description
                                     (skill-metadata-description metadata) remaining)
                  collect (if description
                              (progn
                                (decf remaining (+ 2 (length description)))
                                (skill--catalog-line metadata :description description))
                              line)))
      (values (skill--catalog-compose lines omitted :prefix prefix :guidance guidance)
              (- count omitted)
              omitted))))
