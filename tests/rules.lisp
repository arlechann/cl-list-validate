(defpackage #:list-validate/tests/rules
  (:use #:cl
        #:rove))
(in-package #:list-validate/tests/rules)

(defclass broken-print-object () ())

(defmethod print-object ((obj broken-print-object) stream)
  (declare (ignore obj stream))
  (error "intentional print-object failure"))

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

(deftest list-rule-input-shape
  (testing "非正規リストはリストやシーケンスとして受理しない"
    (let ((input '((:key . 1) . :tail)))
      (dolist (rule '(:list (:list :pass) :alist :plist
                      (:min-length 0) (:max-length 2)))
        (ok (handler-case
                (progn (list-validate:validate input (list rule)) nil)
              (list-validate:validation-error () t)
              (type-error () nil))))
      (dolist (rule '(:list (:list :identity) (:map :identity) (:join ",")))
        (ok (handler-case
                (progn (list-validate:parse input (list rule)) nil)
              (list-validate:validation-parse-error () t)
              (type-error () nil))))))
  (testing "循環リストの失敗時に元の入力とルールを取得し、条件を表示できる"
    (let ((input (list :prefix :first :second)))
      (setf (cdddr input) (cdr input))
      (ok (handler-case
              (progn (list-validate:validate input '(:list)) nil)
            (list-validate:validation-error (condition)
              (and (eq input (list-validate:validation-error-value condition))
                   (equal '(:list) (list-validate:validation-error-rules condition))
                   (search "Validation Error" (princ-to-string condition))))))
      (ok (handler-case
              (progn (list-validate:parse input '(:list)) nil)
            (list-validate:validation-parse-error (condition)
              (and (eq input (list-validate:validation-parse-error-value condition))
                   (equal '(:list) (list-validate:validation-parse-error-rules condition))
                   (search "Parse Error" (princ-to-string condition))))))))
  (testing "循環の検出後は代替ルールや否定で成功しない"
    (let ((input (list 1)))
      (setf (cdr input) input)
      (dolist (rules '(((:or :list :pass)) ((:not :list))))
        (ok (handler-case
                (progn (list-validate:validate input rules) nil)
              (list-validate:validation-error () t))))
      (dolist (rules '(((:or :list :identity)) ((:not :list))))
        (ok (handler-case
                (progn (list-validate:parse input rules) nil)
              (list-validate:validation-parse-error () t)))))))

(deftest parser-empty-list-sequences
  (testing "空のシーケンスを空リストへ変換する"
    (dolist (input '(nil #() ""))
      (ok (handler-case
              (null (list-validate:parse input '(:list)))
            (list-validate:validation-parse-error () nil))))
    (ok (eq :present
            (list-validate:parse #() '((:or :list (:default :absent))
                                       (:default :present)))))
    (ok (handler-case
            (progn (list-validate:parse #() '((:list :identity))) nil)
          (list-validate:validation-parse-error () t)))))

(deftest numeric-parsers-use-decimal-syntax
  (testing "前後の空白は :trim を明示したときに除去する"
    (dolist (case '((:integer "42" 42) (:float "1.5" 1.5)
                    (:number "42" 42) (:number "1.5" 1.5)))
      (destructuring-bind (rule text expected) case
        (dolist (input (list (concatenate 'string " " text)
                             (concatenate 'string text " ")))
          (ok (handler-case
                  (progn (list-validate:parse input (list rule)) nil)
                (list-validate:validation-parse-error () t)))
          (ok (eql expected (list-validate:parse input (list :trim rule))))))))
  (testing "小数と指数を10進数として読み、指数マーカーに応じた型を返す"
    (let ((*read-base* 16)
          (*read-default-float-format* 'double-float))
      (ok (eql -125.0 (list-validate:parse "-1.25e+2" '(:float))))
      (ok (eql 0.125d0 (list-validate:parse "+.125d0" '(:number))))
      (ok (eql 100.0 (list-validate:parse "1e2" '(:number))))
      (ok (eql 10 (list-validate:parse "+10" '(:integer))))
      (ok (eql 42 (list-validate:parse "42" '(:number))))))
  (testing "極端に小さい値も浮動小数のゼロに丸める"
    (ok (handler-case
            (zerop (list-validate:parse "1e-999999999999999999999" '(:float)))
          (list-validate:validation-parse-error () nil))))
  (testing "リーダ構文や不完全な指数を拒否し、シンボルを登録しない"
    (let* ((*package* (make-package (gensym "NUMERIC-PARSER-TEST-") :use nil))
           (name "INVALID-NUMERIC-INPUT"))
      (unwind-protect
           (progn
             (dolist (rule '(:float :number))
               (dolist (input (list name "#|comment|#1.5" "1.5;comment"
                                    "1e" "1e+" ".e1" "1e999999999999999999999"))
                 (ok (handler-case
                         (progn (list-validate:parse input (list rule)) nil)
                       (list-validate:validation-parse-error () t)))))
             (ok (null (nth-value 1 (find-symbol name)))))
        (delete-package *package*)))))

(deftest real-number-bounds
  (testing "実数の上下限を含み、複素数の入力と境界を拒否する"
    (dolist (rule '((:min 1/2) (:max 1/2) (:between 1/2 1/2)))
      (ok (eql 1/2 (list-validate:validate 1/2 (list rule))))
      (ok (handler-case
              (progn (list-validate:validate #c(1 2) (list rule)) nil)
            (list-validate:validation-error () t)
            (type-error () nil))))
    (dolist (rule '((:min #c(1 2)) (:max #c(1 2))
                    (:between #c(1 2) 3) (:between 0 #c(1 2))))
      (ok (handler-case
              (progn (list-validate:validate 1 (list rule)) nil)
            (list-validate:validation-error () t)
            (type-error () nil))))))
