(defpackage list-validate/tests/validate
  (:use :cl
        :rove))
(defpackage #:list-validate/tests/rules-a)
(defpackage #:list-validate/tests/rules-b)
(in-package :list-validate/tests/validate)

(defclass broken-print-object () ())

(defmethod print-object ((obj broken-print-object) stream)
  (declare (ignore obj stream))
  (error "intentional print-object failure"))

(deftest validate-function
  (testing "実行時に決めたルールでデータを検証し、元の値を返す"
    (let ((value (list 10 "alice"))
          (rules (list (list :list :integer :string))))
      (ok (eq value (list-validate:validate value rules)))))
  (testing "単一値の検証に失敗すると未指定のフィールド、入力値、ルールを通知する"
    (ok (equal '(nil "10" (:integer))
               (handler-case (list-validate:validate "10" '(:integer))
                 (list-validate:validation-error (condition)
                   (list (list-validate:validation-error-field condition)
                         (list-validate:validation-error-value condition)
                         (list-validate:validation-error-rules condition))))))))

(deftest parse-function
  (testing "実行時に決めたルールを前から適用し、変換結果を返す"
    (let ((rules (list :trim :integer)))
      (ok (eql 10 (list-validate:parse " 10 " rules))))
    (ok (equal '(1 2) (list-validate:parse '("1" "2") '((:map :integer)))))
    (ok (null (list-validate:parse "unused" '(:drop)))))
  (testing "パースに失敗すると入力値、ルール、未指定のフィールドを通知する"
    (ok (equal '(nil "bad" (:trim :integer))
               (handler-case (list-validate:parse "bad" '(:trim :integer))
                 (list-validate:validation-parse-error (condition)
                   (list (list-validate:validation-parse-error-field condition)
                         (list-validate:validation-parse-error-value condition)
                         (list-validate:validation-parse-error-rules condition))))))))

(deftest optional-condition-field
  (testing "公開の単一値関数は :field を受け付けない"
    (dolist (function (list #'list-validate:validate #'list-validate:parse))
      (ok (handler-case
              (progn (funcall function 10 '(:integer) :field :id) nil)
            (program-error () t)))))
  (testing "フィールドを渡さずに条件を作れ、レポートにもフィールドが現れない"
    (let ((validation (make-condition 'list-validate:validation-error
                                      :value "bad" :rules '(:integer)))
          (parsing (make-condition 'list-validate:validation-parse-error
                                   :value "bad" :rules '(:integer))))
      (ok (null (list-validate:validation-error-field validation)))
      (ok (null (list-validate:validation-parse-error-field parsing)))
      (ok (string= "Validation Error: value = \"bad\", rules = (:INTEGER)"
                   (princ-to-string validation)))
      (ok (string= "Parse Error: value = \"bad\", rules = (:INTEGER)"
                   (princ-to-string parsing)))))
  (testing "コレクションのレポートにはキーや0始まりの位置が現れる"
    (ok (search "field = :ID, "
                (princ-to-string
                 (handler-case (list-validate:validate-alist '((:id :integer)) '((:id . "bad")))
                   (list-validate:validation-error (condition) condition)))))
    (ok (search "field = 0, "
                (princ-to-string
                 (handler-case (list-validate:parse-list '((:integer)) '("bad"))
                   (list-validate:validation-parse-error (condition) condition)))))))

(deftest collection-validation-functions
  (testing "list・alist・plistを実行時のルールで検証し、元の入力を返す"
    (let ((list-value (list 10 20 30))
          (alist-value (list (cons :id 10) (cons "name" "alice")))
          (plist-value (list :id 10 :id "ignored" "name" "alice"))
          (list-rules (list '(:integer) '(&rest :integer)))
          (key-rules (list '("name" :string) '(:id :integer))))
      (ok (eq list-value (list-validate:validate-list list-rules list-value)))
      (ok (eq alist-value (list-validate:validate-alist key-rules alist-value)))
      (ok (eq plist-value (list-validate:validate-plist key-rules plist-value)))))
  (testing "失敗したリスト要素の位置と入力値を通知する"
    (ok (equal '(1 "bad")
               (handler-case
                   (list-validate:validate-list '((:integer) (&rest :integer)) '(10 "bad"))
                 (list-validate:validation-error (condition)
                   (list (list-validate:validation-error-field condition)
                         (list-validate:validation-error-value condition))))))))

(deftest collection-parsing-functions
  (testing "指定した項目をルール順に変換し、入力と同じ形式で返す"
    (let ((rules (list '(:id :trim :integer) '("name" :trim))))
      (ok (equal '((:id . 10) ("name" . "alice"))
                 (list-validate:parse-alist rules
                                            '(("name" . " alice ") (:id . " 10 ") (:extra . 1)))))
      (ok (equal '(:id 10 "name" "alice")
                 (list-validate:parse-plist rules
                                            '("name" " alice " :id " 10 " :id "bad")))))
    (ok (equal '(10 20 30)
               (list-validate:parse-list '((:integer) (&rest :integer)) '("10" "20" "30")))))
  (testing "不足した要素をnilとして処理し、指定のない余剰要素を省く"
    (ok (equal '(10 nil) (list-validate:parse-list '((:integer) nil) '("10"))))
    (ok (equal '(10) (list-validate:parse-list '((:integer)) '("10" "ignored")))))
  (testing "最初に失敗したフィールドのキー、入力値、ルールを通知する"
    (ok (equal '(:id "bad" (:trim :integer))
               (handler-case
                   (list-validate:parse-plist '((:id :trim :integer) (:name :integer))
                                              '(:name 42 :id "bad"))
                 (list-validate:validation-parse-error (condition)
                   (list (list-validate:validation-parse-error-field condition)
                         (list-validate:validation-parse-error-value condition)
                         (list-validate:validation-parse-error-rules condition))))))))

(deftest validate-and-parse-let
  (testing "検証した値を順に束縛し、後続の式から参照できる"
    (let ((count 0)
          (rules '(:integer)))
      (ok (equal '(1 2 1)
                 (list-validate:validate-let ((first (incf count) rules)
                                             (second (1+ first) rules))
                   (list first second count))))))
  (testing "変換した値を順に束縛し、ルール式からも参照できる"
    (ok (equal '(10 10)
               (list-validate:parse-let ((first "10" '(:integer))
                                        (second nil (list (list :default first))))
                 (list first second)))))
  (testing "ルール式を省略すると入力値をそのまま束縛する"
    (ok (eq :value (list-validate:validate-let ((value :value)) value)))
    (ok (eq :value (list-validate:parse-let ((value :value)) value))))
  (testing "束縛に複数のルール式を書くとエラーになる"
    (ok (handler-case
            (progn
              (macroexpand-1 '(list-validate:validate-let ((id 10 nil nil)) id))
              nil)
          (error () t)))
    (ok (handler-case
            (progn
              (macroexpand-1 '(list-validate:parse-let ((id "10" nil nil)) id))
              nil)
          (error () t))))
  (testing "失敗時は束縛名を通知し、後続の式を評価しない"
    (let ((count 0))
      (ok (eq 'id
              (handler-case
                  (list-validate:validate-let ((id "bad" '(:integer))
                                               (later (incf count) nil))
                    (list id later))
                (list-validate:validation-error (condition)
                  (list-validate:validation-error-field condition)))))
      (ok (zerop count)))
    (ok (eq 'id
            (handler-case (list-validate:parse-let ((id "bad" '(:integer))) id)
              (list-validate:validation-parse-error (condition)
                (list-validate:validation-parse-error-field condition)))))))

(deftest validate-success
  (testing "validate が正常系で値を束縛する"
    (ok (equal
         (list-validate:validate-alist-let ((id :id :required :integer)
                                  (name "name" :required (:max-length 32)))
           '((:id . 10) ("name" . "alice"))
           (list id name))
         '(10 "alice")))))

(deftest validate-error
  (testing "validate が異常系で validation-error を送出する"
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((id :id :required :integer))
                '((:id . "10"))
                id)
              nil)
          (list-validate:validation-error () t)))))

(deftest validate-without-rules
  (testing "validate はルール未指定時に pass する"
    (ok (equal
         (list-validate:validate-alist-let ((id :id))
           '((:id . 10))
           id)
         10))))

(deftest parse-success
  (testing "parse が文字列を整数に変換する"
    (ok (equal
         (list-validate:parse-alist-let ((id :id :integer)
                               (name "name" :string))
           '((:id . "10") ("name" . "alice"))
           (list id name))
         '(10 "alice")))))

(deftest parse-error
  (testing "parse が変換失敗時に validation-parse-error を送出する"
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((id :id :integer))
                '((:id . "abc"))
                id)
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest parse-without-rules
  (testing "parse はルール未指定時に :identity として動作する"
    (ok (equal
         (list-validate:parse-alist-let ((id :id))
           '((:id . "10"))
           id)
         "10"))))

(deftest validate-value-macro
  (testing "validate-value は単一値を検証できる"
    (ok (equal
         (list-validate:validate-value (id 10 :required :integer)
           id)
         10))
    (ok (equal
         (list-validate:validate-value (id 10)
           id)
         10))
    (ok (handler-case
            (progn
              (list-validate:validate-value (id "10" :integer)
                id)
              nil)
          (list-validate:validation-error () t)))))

(deftest parse-value-macro
  (testing "parse-value は単一値をパースできる"
    (ok (equal
         (list-validate:parse-value (id "10" :integer)
           id)
         10))
    (ok (equal
         (list-validate:parse-value (id "10")
           id)
         "10"))
    (ok (handler-case
            (progn
              (list-validate:parse-value (id "abc" :integer)
                id)
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest parse+validate-functions
  (testing "実行時に組み立てたルールで単一値と各種コレクションを変換し、変換結果を検証する"
    (let* ((rules (list '(:parse :trim :integer)
                        '(:validate :integer (:min 1))))
           (key-rules (list (cons :id rules))))
      (ok (eql 10 (list-validate:parse+validate " 10 " rules)))
      (ok (equal '(10 20)
                 (list-validate:parse+validate-list (list rules (cons '&rest rules))
                                                    '("10" "20"))))
      (ok (equal '((:id . 10))
                 (list-validate:parse+validate-alist key-rules
                                                     '((:id . "10") (:extra . t)))))
      (ok (equal '(:id 10)
                 (list-validate:parse+validate-plist key-rules
                                                     '(:id "10" :id "bad"))))))
  (testing "パース失敗時は変換前の入力とパースルールを通知する"
    (ok (equal '(:id "bad" (:integer))
               (handler-case
                   (list-validate:parse+validate "bad" '((:parse :integer)) :field :id)
                 (list-validate:validation-parse-error (condition)
                   (list (list-validate:validation-parse-error-field condition)
                         (list-validate:validation-parse-error-value condition)
                         (list-validate:validation-parse-error-rules condition)))))))
  (testing "各要素の検証は次の要素のパースに先行する"
    (ok (equal '(0 0 ((:min 1)))
               (handler-case
                   (list-validate:parse+validate-list
                    '((&rest (:parse :integer) (:validate (:min 1)))) '("0" "bad"))
                 (list-validate:validation-error (condition)
                   (list (list-validate:validation-error-field condition)
                         (list-validate:validation-error-value condition)
                         (list-validate:validation-error-rules condition))))))))

(deftest parse+validate-let-macro
  (testing "変換後に検証し、後続の値式やルール式から参照できる"
    (ok (equal '(10 11 :unchanged)
               (list-validate:parse+validate-let
                   ((first "10" '((:parse :integer) (:validate :integer)))
                    (second (1+ first) (list (list :validate (list :min first))))
                    (third :unchanged))
                 (list first second third)))))
  (testing "検証失敗時には束縛名と変換済みの値を通知する"
    (ok (equal '(id 11)
               (handler-case
                   (list-validate:parse+validate-let
                       ((id "11" '((:parse :integer) (:validate (:max 10)))))
                     id)
                 (list-validate:validation-error (condition)
                   (list (list-validate:validation-error-field condition)
                         (list-validate:validation-error-value condition))))))))

(deftest parse+validate-let-without-validation
  (testing "検証ルールを省略して変換結果を束縛できる"
    (ok (eql 10
             (list-validate:parse+validate-let ((id "10" '((:parse :integer))))
               id))))
  (testing "束縛する値のパースに失敗すると束縛名を通知する"
    (ok (eq 'id
            (handler-case
                (list-validate:parse+validate-let ((id "abc" '((:parse :integer))))
                  id)
              (list-validate:validation-parse-error (condition)
                (list-validate:validation-parse-error-field condition)))))))

(deftest parse+validate-success
  (testing "parse+validate が parse->validate を実行する"
    (ok (equal
         (list-validate:parse+validate-alist-let ((id :id (:parse :integer) (:validate :required :integer))
                                         (name "name" (:parse :string) (:validate :required (:max-length 32))))
           '((:id . "10") ("name" . "alice"))
           (list id name))
         '(10 "alice")))))

(deftest parse+validate-without-validate
  (testing ":validate 未指定でも pass する"
    (ok (equal
         (list-validate:parse+validate-alist-let ((id :id (:parse :integer))
                                         (name "name" (:parse :string)))
           '((:id . "10") ("name" . "alice"))
           (list id name))
         '(10 "alice")))))

(deftest parse+validate-validation-error
  (testing "parse+validate が validate 失敗で validation-error を送出する"
    (ok (handler-case
            (progn
              (list-validate:parse+validate-alist-let ((name "name" (:parse :string) (:validate (:max-length 3))))
                '(("name" . "alice"))
                name)
              nil)
          (list-validate:validation-error () t)))))

(list-validate:define-validator list-validate/tests/rules-a::shared (value)
  (integerp value))

(list-validate:define-validator list-validate/tests/rules-b::shared (value)
  (stringp value))

(list-validate:define-parser list-validate/tests/rules-a::shared (value)
  (values t (list :a value)))

(list-validate:define-parser list-validate/tests/rules-b::shared (value)
  (values t (list :b value)))

(deftest custom-rules-are-package-scoped
  (testing "別パッケージで定義された同名の検証ルールをそれぞれ適用できる"
    (ok (eql 10 (list-validate:validate 10 '(list-validate/tests/rules-a::shared))))
    (ok (equal "10" (list-validate:validate "10" '(list-validate/tests/rules-b::shared))))
    (ok (handler-case
            (progn (list-validate:validate "10" '(list-validate/tests/rules-a::shared)) nil)
          (list-validate:validation-error () t))))
  (testing "別パッケージで定義された同名のパースルールをそれぞれ適用できる"
    (ok (equal '(:a "10") (list-validate:parse "10" '(list-validate/tests/rules-a::shared))))
    (ok (equal '(:b "10") (list-validate:parse "10" '(list-validate/tests/rules-b::shared))))))

(deftest define-validator-detects-empty-arg-redefinition
  (testing "define-validator は0引数ルールの不整合再定義を検出する"
    (let ((tag (intern (format nil "TMP-VALIDATOR-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-validator ,tag (v) t))
      (ok (handler-case
              (progn
                (eval `(list-validate:define-validator (,tag min-value) (v)
                         (declare (ignore min-value))
                         t))
                nil)
            (error () t))))))

(deftest define-validator-around-qualifier
  (testing "define-validator は :around 修飾子を受け付ける"
    (let ((tag (intern (format nil "TMP-AROUND-VALIDATOR-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-validator ,tag (v) (integerp v)))
      (eval `(list-validate:define-validator ,tag :around (v)
               (and (numberp v) (next-validator))))
      (ok (equal
           (eval `(list-validate:validate-alist-let ((v :v ,tag))
                    '((:v . 10))
                  v))
           10))
      (ok (handler-case
              (progn
                (eval `(list-validate:validate-alist-let ((v :v ,tag))
                         '((:v . "10"))
                       v))
                nil)
            (list-validate:validation-error () t))))))

(deftest define-validator-with-resolver-arg
  (testing "define-validator は再帰評価用引数を受け取れる"
    (let ((tag (intern (format nil "TMP-RESOLVER-VALIDATOR-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-validator ,tag (v validate)
               (funcall validate :integer v)))
      (ok (equal
           (eval `(list-validate:validate-alist-let ((v :v ,tag))
                    '((:v . 10))
                  v))
           10))
      (ok (handler-case
              (progn
                (eval `(list-validate:validate-alist-let ((v :v ,tag))
                         '((:v . "10"))
                       v))
                nil)
            (list-validate:validation-error () t))))))

(deftest define-validator-implicit-rule-block
  (testing "define-validator はルール名の暗黙 block を持つ"
    (let ((tag (intern (format nil "TMP-BLOCK-VALIDATOR-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-validator ,tag (v)
               (ignore-errors v)
               (return-from ,tag t)
               nil))
      (ok (equal
           (eval `(list-validate:validate-alist-let ((v :v ,tag))
                    '((:v . "anything"))
                  v))
           "anything")))))

(deftest define-parser-around-qualifier
  (testing "define-parser は :around 修飾子と next-parser を受け付ける"
    (let ((tag (intern (format nil "TMP-AROUND-PARSER-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-parser ,tag (v)
               (if (integerp v)
                   (values t v)
                   (values nil nil))))
      (eval `(list-validate:define-parser ,tag :around (v)
               (if (numberp v)
                   (next-parser)
                   (values nil nil))))
      (ok (equal
           (eval `(list-validate:parse-alist-let ((v :v ,tag))
                    '((:v . 10))
                  v))
           10))
      (ok (handler-case
              (progn
                (eval `(list-validate:parse-alist-let ((v :v ,tag))
                         '((:v . "10"))
                       v))
                nil)
            (list-validate:validation-parse-error () t))))))

(deftest define-parser-with-resolver-arg
  (testing "define-parser は再帰評価用引数を受け取れる"
    (let ((tag (intern (format nil "TMP-RESOLVER-PARSER-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-parser ,tag (v parse)
               (funcall parse :integer v)))
      (ok (equal
           (eval `(list-validate:parse-alist-let ((v :v ,tag))
                    '((:v . "10"))
                  v))
           10))
      (ok (handler-case
              (progn
                (eval `(list-validate:parse-alist-let ((v :v ,tag))
                         '((:v . "abc"))
                       v))
                nil)
            (list-validate:validation-parse-error () t))))))

(deftest define-parser-implicit-rule-block
  (testing "define-parser はルール名の暗黙 block を持つ"
    (let ((tag (intern (format nil "TMP-BLOCK-PARSER-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-parser ,tag (v)
               (ignore-errors v)
               (return-from ,tag (values t :ok))
               (values nil nil)))
      (ok (equal
           (eval `(list-validate:parse-alist-let ((v :v ,tag))
                    '((:v . "anything"))
                  v))
           :ok)))))

(deftest define-parser-detects-empty-arg-redefinition
  (testing "define-parser は0引数ルールの不整合再定義を検出する"
    (let ((tag (intern (format nil "TMP-PARSER-~A" (gensym)) :keyword)))
      (eval `(list-validate:define-parser ,tag (v) (values t v)))
      (ok (handler-case
              (progn
                (eval `(list-validate:define-parser (,tag base) (v)
                         (declare (ignore base))
                         (values t v)))
                nil)
            (error () t))))))

(deftest validate-alist-prefers-first-duplicate
  (testing "validate-alist-let は重複キー時に先頭要素を使う"
    (ok (equal
         (list-validate:validate-alist-let ((id :id :integer))
           '((:id . 10) (:id . "20"))
           id)
         10))))

(deftest parse-alist-prefers-first-duplicate
  (testing "parse-alist-let は重複キー時に先頭要素を使う"
    (ok (equal
         (list-validate:parse-alist-let ((id :id :integer))
           '((:id . "10") (:id . "abc"))
           id)
         10))))

(deftest validate-plist-prefers-first-duplicate
  (testing "validate-plist-let は重複キー時に先頭要素を使う"
    (ok (equal
         (list-validate:validate-plist-let ((id :id :integer))
           '(:id 10 :id "20")
           id)
         10))))

(deftest parse-plist-prefers-first-duplicate
  (testing "parse-plist-let は重複キー時に先頭要素を使う"
    (ok (equal
         (list-validate:parse-plist-let ((id :id :integer))
           '(:id "10" :id "abc")
           id)
         10))))

(deftest parse+validate-plist-success
  (testing "parse+validate-plist-let が parse->validate を実行する"
    (ok (equal
         (list-validate:parse+validate-plist-let ((id :id (:parse :integer) (:validate :integer)))
           '(:id "10")
           id)
         10))))

(deftest validate-upper-lower-string-rules
  (testing "upper-string/lower-string validator が大文字小文字を検証する"
    (ok (equal
         (list-validate:validate-alist-let ((code :code :upper-string)
                                   (name :name :lower-string))
           '((:code . "ABC") (:name . "alice"))
           (list code name))
         '("ABC" "alice")))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((code :code :upper-string))
                '((:code . "AbC"))
                code)
              nil)
          (list-validate:validation-error () t)))))

(deftest parse-upper-lower-string-rules
  (testing "upper-string/lower-string parser が文字列を変換する"
    (ok (equal
         (list-validate:parse-alist-let ((code :code :upper-string)
                                (name :name :lower-string))
           '((:code . "aBc") (:name . "ALIce"))
           (list code name))
         '("ABC" "alice")))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((code :code :upper-string))
                '((:code . 123))
                code)
              nil)
              (list-validate:validation-parse-error () t)))))

(deftest validate-list-by-definition-order
  (testing "validate-list-let は定義順で要素を束縛する"
    (ok (equal
         (list-validate:validate-list-let ((id :integer)
                                 (name))
           '(10 "alice")
           (list id name))
         '(10 "alice")))))

(deftest parse-list-by-definition-order
  (testing "parse-list-let は定義順で要素をパースする"
    (ok (equal
         (list-validate:parse-list-let ((id :integer)
                              (name :string))
           '("10" "alice")
           (list id name))
         '(10 "alice")))))

(deftest parse+validate-list-by-definition-order
  (testing "parse+validate-list-let は定義順で parse->validate を実行する"
    (ok (equal
         (list-validate:parse+validate-list-let ((id (:parse :integer) (:validate :required :integer))
                                        (name (:parse :string) (:validate :required (:max-length 32))))
           '("10" "alice")
           (list id name))
         '(10 "alice")))))

(deftest validate-list-rest-pattern
  (testing "validate-list-let は &rest パターンを検証して束縛する"
    (ok (equal
         (list-validate:validate-list-let ((head :integer)
                                  (tail (&rest :integer)))
           '(1 2 3)
           (list head tail))
         '(1 (2 3))))
    (ok (handler-case
            (progn
              (list-validate:validate-list-let ((head :integer)
                                       (tail (&rest :integer)))
                '(1 2 "x")
                (list head tail))
              nil)
          (list-validate:validation-error () t)))))

(deftest parse-list-rest-pattern
  (testing "parse-list-let は &rest パターンを順番にパースする"
    (ok (equal
         (list-validate:parse-list-let ((head :integer)
                               (tail (&rest :integer)))
           '("1" "2" "3")
           (list head tail))
         '(1 (2 3))))
    (ok (handler-case
            (progn
              (list-validate:parse-list-let ((head :integer)
                                    (tail (&rest :integer)))
                '("1" "x")
                (list head tail))
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest parse+validate-list-rest-pattern
  (testing "parse+validate-list-let は &rest パターンで parse->validate を実行する"
    (ok (equal
         (list-validate:parse+validate-list-let ((head (:parse :integer) (:validate :integer))
                                        (tail (&rest (:parse :integer) (:validate :integer))))
           '("1" "2" "3")
           (list head tail))
         '(1 (2 3))))
    (ok (handler-case
            (progn
              (list-validate:parse+validate-list-let ((head (:parse :integer) (:validate :integer))
                                             (tail (&rest (:parse :integer) (:validate :integer))))
                '("1" "2" "x")
                (list head tail))
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest list-rest-pattern-shape-errors
  (testing "&rest の定義が不正な場合はエラーになる"
    (ok (handler-case
            (progn
              (macroexpand-1
               '(list-validate:validate-list-let ((a :integer)
                                         (b (&rest :integer))
                                         (c (&rest :string)))
                  '(1 2 3)
                  (list a b c)))
              nil)
          (error () t)))
    (ok (handler-case
            (progn
              (macroexpand-1
               '(list-validate:parse-list-let ((a (&rest :integer))
                                      (b :integer))
                  '(1 2 3)
                  (list a b)))
              nil)
          (error () t)))))

(deftest list-rules-handle-short-and-long-input
  (testing "list系APIは要素不足をnil、余剰要素を無視する"
    (ok (equal
         (list-validate:parse-list-let ((id :integer)
                              (name))
           '("10")
           (list id name))
         '(10 nil)))
    (ok (equal
         (list-validate:validate-list-let ((id :integer))
           '(10 "ignored")
           id)
         10))))

(deftest validation-error-readers
  (testing "validation-error のreaderで各フィールドを取得できる"
    (handler-case
        (progn
          (list-validate:validate-alist-let ((id :id :integer))
            '((:id . "x"))
            id)
          (fail "validation-error が送出されるべき"))
      (list-validate:validation-error (e)
        (ok (equal :id (list-validate:validation-error-field e)))
        (ok (equal "x" (list-validate:validation-error-value e)))
        (ok (equal '(:integer) (list-validate:validation-error-rules e)))))))

(deftest validation-parse-error-readers
  (testing "validation-parse-error のreaderで各フィールドを取得できる"
    (handler-case
        (progn
          (list-validate:parse-alist-let ((id :id :integer))
            '((:id . "x"))
            id)
          (fail "validation-parse-error が送出されるべき"))
      (list-validate:validation-parse-error (e)
        (ok (equal :id (list-validate:validation-parse-error-field e)))
        (ok (equal "x" (list-validate:validation-parse-error-value e)))
        (ok (equal '(:integer) (list-validate:validation-parse-error-rules e)))))))

(deftest single-parameterized-rest-rule
  (testing "検証ルール :or に引数付きのルールを1個渡せる"
    (ok (eql 2 (list-validate:validate 2 '((:or (:min 1))))))
    (ok (handler-case
            (progn (list-validate:validate 0 '((:or (:min 1)))) nil)
          (list-validate:validation-error () t))))
  (testing "パースルール :chain に引数付きのルールを1個渡せる"
    (ok (eql 10 (list-validate:parse nil '((:chain (:default 10))))))))

(deftest validator-or-not-rules
  (testing "validator :or/:not ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:or :integer (:max-length 3))))
           '((:v . 10))
           v)
         10))
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:not :integer)))
           '((:v . "abc"))
           v)
         "abc"))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:or :integer (:max-length 3))))
                '((:v . "abcd"))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-and-rules
  (testing "validator :and ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:and :required :integer)))
           '((:v . 10))
           v)
         10))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:and :required :integer)))
                '((:v . "10"))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-string-number-float-rules
  (testing "validator :string/:number/:float ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((s :s :string)
                                        (n :n :number)
                                        (f :f :float))
           '((:s . "abc") (:n . 10) (:f . 1.5))
           (list s n f))
         '("abc" 10 1.5)))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((f :f :float))
                '((:f . 1))
                f)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-list-rules
  (testing "validator :list/(:list ...) ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v :list))
           '((:v . (1 2 3)))
           v)
         '(1 2 3)))
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:list :integer :string)))
           '((:v . (1 "a")))
           v)
         '(1 "a")))
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:list :integer (:list :integer :integer))))
           '((:v . (1 (2 3))))
           v)
         '(1 (2 3))))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:list :integer :string)))
                '((:v . (1 2)))
                v)
              nil)
          (list-validate:validation-error () t)))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:list :integer :string)))
                '((:v . (1 "a" "extra")))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-alist-rules
  (testing "validator :alist/(:alist ...) ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v :alist))
           '((:v . ((:id . 10) ("name" . "alice"))))
           v)
         '((:id . 10) ("name" . "alice"))))
    (ok (equal
         (list-validate:validate-alist-let
             ((v :v (:alist :id :integer "name" :string)))
           '((:v . ((:id . 10) ("name" . "alice"))))
           v)
         '((:id . 10) ("name" . "alice"))))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let
                  ((v :v (:alist :id :integer "name" :string)))
                '((:v . ((:id . "10") ("name" . "alice"))))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-plist-rules
  (testing "validator :plist/(:plist ...) ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v :plist))
           '((:v . (:id 10 "name" "alice")))
           v)
         '(:id 10 "name" "alice")))
    (ok (equal
         (list-validate:validate-alist-let
             ((v :v (:plist :id :integer "name" :string)))
           '((:v . (:id 10 "name" "alice")))
           v)
         '(:id 10 "name" "alice")))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let
                  ((v :v (:plist :id :integer "name" :string)))
                '((:v . (:id "10" "name" "alice")))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-min-max-between-rules
  (testing "validator :min/:max/:between ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:min 1) (:max 10) (:between 1 10)))
           '((:v . 5))
           v)
         5))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:between 1 10)))
                '((:v . 11))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-length-rules
  (testing "validator :min-length/:length/:max-length ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:min-length 2) (:length 3) (:max-length 4)))
           '((:v . "abc"))
           v)
         "abc"))
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:min-length 2) (:max-length 4)))
           '((:v . (1 2 3)))
           v)
         '(1 2 3)))
    (ok (equalp
         (list-validate:validate-alist-let ((v :v (:min-length 2) (:max-length 4)))
           '((:v . #(1 2 3)))
           v)
         #(1 2 3)))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:length 3)))
                '((:v . "ab"))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest validator-one-of-rule
  (testing "validator :one-of ルールが動作する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v (:one-of ("draft" "published"))))
           '((:v . "draft"))
           v)
         "draft"))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v (:one-of ("draft" "published"))))
                '((:v . "archived"))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest parser-or-not-rules
  (testing "parser :or/:not ルールが動作する"
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:or :integer :string)))
           '((:v . "10"))
           v)
         10))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:not :string)))
                '((:v . 10))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:not :string)))
                '((:v . "abc"))
                v)
              nil)
              (list-validate:validation-parse-error () t)))))

(deftest parser-and-rules
  (testing "parser :and ルールが動作する"
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:and :integer :integer)))
           '((:v . "10"))
           v)
         10))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:and :integer :string)))
           '((:v . "10"))
           v)
         "10"))))

(deftest parser-list-rules
  (testing "parser :list/(:list ...) ルールが動作する"
    (ok (equal
         (list-validate:parse-alist-let ((v :v :list))
           '((:v . (1 "a")))
           v)
         '(1 "a")))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:list :integer :string)))
           '((:v . ("10" "a")))
           v)
         '(10 "a")))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:list :integer :string)))
           '((:v . #("10" "a")))
           v)
         '(10 "a")))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:list :integer :string)))
                '((:v . ("x" "a")))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:list :integer :string)))
                '((:v . ("10")))
                v)
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest parser-additional-rules
  (testing "追加 parser ルール (:float/:number/:boolean/:keyword/:symbol/:split/:join/:trim/:null-if-empty/:map/:chain) が動作する"
    (let ((f (list-validate:parse-alist-let ((v :v :float))
               '((:v . "1.25"))
               v)))
      (ok (floatp f))
      (ok (= f 1.25)))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :number))
           '((:v . "10"))
           v)
         10))
    (let ((n (list-validate:parse-alist-let ((v :v :number))
               '((:v . "2.5"))
               v)))
      (ok (numberp n))
      (ok (= n 2.5)))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :boolean))
           '((:v . "true"))
           v)
         t))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :boolean))
           '((:v . "0"))
           v)
         nil))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :keyword))
           '((:v . "foo"))
           v)
         :FOO))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :keyword))
           '((:v . bar))
           v)
         :BAR))
    (let ((sym (list-validate:parse-alist-let ((v :v :symbol))
                 '((:v . "foo"))
                 v)))
      (ok (symbolp sym))
      (ok (string= (symbol-name sym) "FOO")))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :string))
           '((:v . 123))
           v)
         "123"))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :trim))
           '((:v . "  abc  "))
           v)
         "abc"))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :null-if-empty))
           '((:v . "   "))
           v)
         nil))
    (ok (equal
         (list-validate:parse-alist-let ((v :v :null-if-empty))
           '((:v . "abc"))
           v)
         "abc"))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:split ",")))
           '((:v . "a,b,c"))
           v)
         '("a" "b" "c")))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:join "-")))
           '((:v . ("a" "b" "c")))
           v)
         "a-b-c"))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:map :integer)))
           '((:v . #("1" "2" "3")))
           v)
         '(1 2 3)))
    (ok (equal
         (list-validate:parse-alist-let ((v :v (:chain :trim :integer)))
           '((:v . " 10 "))
           v)
         10))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v :float))
                '((:v . "x"))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v :boolean))
                '((:v . "maybe"))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:map :integer)))
                '((:v . ("1" "x")))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v (:chain :trim :integer)))
                '((:v . "x"))
                v)
              nil)
          (list-validate:validation-parse-error () t)))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v :string))
                (list (cons :v (make-instance 'broken-print-object)))
                v)
              nil)
          (list-validate:validation-parse-error () t)))))

(deftest optional-rule-order
  (testing ":optional は前方指定時のみ後続ルールをスキップできる"
    (ok (equal
         (list-validate:validate-alist-let ((id :id :optional :integer))
           '((:id . nil))
           id)
         nil))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((id :id :integer :optional))
                '((:id . nil))
                id)
              nil)
          (list-validate:validation-error () t)))))

(deftest default-rule-order
  (testing "(:default ...) は前方指定時のみ後続パーサーに値を渡せる"
    (ok (equal
         (list-validate:parse-alist-let ((id :id (:default "10") :integer))
           '()
           id)
         10))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((id :id :integer (:default "10")))
                '()
                id)
              nil)
              (list-validate:validation-parse-error () t)))))

(deftest null-validator-rule
  (testing ":null は nil のみを許容する"
    (ok (equal
         (list-validate:validate-alist-let ((v :v :null))
           '((:v . nil))
           v)
         nil))
    (ok (handler-case
            (progn
              (list-validate:validate-alist-let ((v :v :null))
                '((:v . 1))
                v)
              nil)
          (list-validate:validation-error () t)))))

(deftest drop-parser-rule
  (testing ":drop は値を捨てて nil を返す"
    (ok (equal
         (list-validate:parse-alist-let ((v :v :drop))
           '((:v . "anything"))
           v)
         nil))
    (ok (handler-case
            (progn
              (list-validate:parse-alist-let ((v :v :drop :integer))
                '((:v . "10"))
                v)
              nil)
          (list-validate:validation-parse-error () t)))))
