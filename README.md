# list-validate

`list-validate` は Common Lisp で書かれた、宣言的な parse / validate 用ユーティリティです。  
`alist` / `plist` / `list` / 単一値に対して、ルールを前方から順番に適用できます。

## 特徴

- `validate` / `parse`: ルールのリストを受け取る関数
- `validate-let` / `parse-let`: 検証済みの値や変換結果を束縛するマクロ
- `parse+validate` / `parse+validate-let`: 変換後に検証する関数と束縛マクロ
- `define-validator` / `define-parser` によるルール拡張
- 失敗時は `validation-error` / `validation-parse-error` を送出

## インストール

ASDF からロードします。

```lisp
(asdf:load-system :list-validate)
```

## テスト実行

```bash
make test
```

## 基本例

### 関数と束縛マクロ

```lisp
(let ((parser-rules '(:trim :integer))
      (validator-rules '((:min 1))))
  (list-validate:validate
   (list-validate:parse " 10 " parser-rules)
   validator-rules))
;; => 10

(let ((input '(:id "10" :name "alice")))
  (list-validate:parse-let ((id (getf input :id) '(:integer)))
    (list-validate:validate-let ((name (getf input :name) '(:string)))
      (list id name))))
;; => (10 "alice")
```

`(validate value rules)` は成功時に元の値を返し、`(parse value rules)` は変換結果を返します。`rules` は適用順に並べたルールのリストで、`nil` なら入力値をそのまま返します。

束縛マクロでは各束縛を `(変数 値式 [ルール式])` の形で指定します。ルール式は省略できます。束縛順は `let*` と同じで、後続の値式やルール式は先に束縛された変数を参照できます。失敗時の条件には束縛する変数のシンボルが入ります。

### alist

```lisp
(list-validate:parse+validate-alist
 '((:id (:parse :integer) (:validate :required :integer))
   ("name" (:parse :string) (:validate :required (:max-length 32))))
 '((:id . "10") ("name" . "alice")))
;; => ((:id . 10) ("name" . "alice"))

(list-validate:parse+validate-alist-let
    ((id :id (:parse :integer) (:validate :required :integer))
     (name "name" (:parse :string) (:validate :required (:max-length 32))))
  '((:id . "10") ("name" . "alice"))
  (list id name))
;; => (10 "alice")
```

### list

```lisp
(list-validate:parse-list '((:integer) (&rest :integer))
                          '("1" "2" "3"))
;; => (1 2 3)

(list-validate:parse-list-let
    ((head :integer)
     (tail (&rest :integer)))
  '("1" "2" "3")
  (list head tail))
;; => (1 (2 3))
```

### alist・plist の関数と束縛マクロ

```lisp
(let ((rules '((:id :trim :integer) ("name" :trim))))
  (list-validate:parse-plist rules '("name" " alice " :id "10" :extra t)))
;; => (:id 10 "name" "alice")

(list-validate:validate-alist-let ((id :id :integer)
                                   (name "name" :string))
    '((:id . 10) ("name" . "alice"))
  (list id name))
;; => (10 "alice")
```

コレクション用の関数は `(validate-list rules input)` や `(parse-alist rules input)` のように、ルールを先に、入力を後に取ります。list は位置ごとにルールのリストを並べ、末尾に `(&rest ルール ...)` を指定できます。alist・plist は `(キー ルール ...)` を並べます。指定した位置やキーに値がなければ `nil` を使い、重複キーは入力の先頭の値を使います。

`validate-*` 関数は成功時に元の入力を返します。`parse-*` と `parse+validate-*` の関数は指定した項目をルール順に変換し、入力と同じ形式で返します。失敗時の条件には、list なら0始まりの位置、alist・plist ならキーが入ります。

束縛マクロは `(parse-list-let 束縛指定 入力 本体 ...)` の形です。alist・plist では `(変数 キー ルール ...)`、list では `(変数 ルール ...)` を指定します。list の末尾は `(変数 (&rest ルール ...))` で残りの要素をまとめて束縛できます。

### 単一値

```lisp
(list-validate:validate 10 '(:required :integer))
;; => 10

(list-validate:parse "10" '(:integer))
;; => 10

(list-validate:parse+validate "10"
                              '((:parse :integer) (:validate :required :integer)))
;; => 10

(list-validate:parse+validate-let
    ((id "10" '((:parse :integer) (:validate :required :integer))))
  id)
;; => 10
```

`parse+validate` のルールは `(:parse ...)` と `(:validate ...)` のリストです。コレクションでは項目ごとに同じルールを指定し、その項目の変換と検証が成功してから次の項目に進みます。パースの指定を省略するとそのままの値を使い、検証の指定を省略すると変換結果をそのまま返します。

## 主な公開インターフェース

- `validate`
- `parse`
- `validate-let`
- `parse-let`
- `validate-alist`
- `validate-plist`
- `validate-list`
- `validate-value`
- `parse-alist`
- `parse-plist`
- `parse-list`
- `parse-value`
- `validate-alist-let`
- `validate-plist-let`
- `validate-list-let`
- `parse-alist-let`
- `parse-plist-let`
- `parse-list-let`
- `parse+validate`
- `parse+validate-alist`
- `parse+validate-plist`
- `parse+validate-list`
- `parse+validate-let`
- `parse+validate-alist-let`
- `parse+validate-plist-let`
- `parse+validate-list-let`
- `define-validator`
- `define-parser`

## 定義済みルール

### Validator ルール

- `:required`: `nil` と空文字列を不許可
- `:pass`: 常に成功
- `:optional`: 値が `nil` の場合は後続の validator をスキップして成功
- `:integer`: 整数判定
- `:string`: 文字列判定
- `:number`: 数値判定
- `:float`: 浮動小数判定
- `:null`: `nil` 判定
- `:upper-string`: 全て大文字の文字列
- `:lower-string`: 全て小文字の文字列
- `(:or &rest rules)`: いずれかのルールが成功
- `(:and &rest rules)`: 全てのルールが成功
- `(:not rule)`: ルール結果を否定
- `(:min min-value)`: 実数が実数の下限以上
- `(:max max-value)`: 実数が実数の上限以下
- `(:between min max)`: 実数が実数の範囲内（両端を含む）
- `(:min-length n)`: `sequence` 長が `n` 以上
- `(:length n)`: 文字列長が `n` と一致
- `(:max-length n)`: `sequence` 長が `n` 以下
- `(:one-of values)`: 値が候補集合に含まれる
- `(:list &rest rules)`: リストの各要素を順に検証
- `(:alist &rest key-rule-pairs)`: alist のキー単位で検証
- `(:plist &rest key-rule-pairs)`: plist のキー単位で検証

リストやシーケンスを要求するルールは、末尾が `nil` のリストを受け付けます。循環リストを検出すると、その値のルール評価を中断してエラーにします。

### Parser ルール

- `:identity`: 値をそのまま返す
- `:drop`: 値を捨てて `nil` を返す
- `(:default default-value)`: 値が `nil` のときデフォルト値を使う
- `:integer`: 文字列を整数へ変換
- `:float`: 文字列を浮動小数へ変換
- `:number`: 文字列を整数または浮動小数へ変換
- `:boolean`: 真偽値相当の値へ変換
- `:keyword`: keyword シンボルへ変換
- `:symbol`: シンボルへ変換
- `:string`: 文字列化を試みる（`princ-to-string`）
- `:trim`: 前後空白を除去
- `:null-if-empty`: 空文字/空白文字列を `nil` に正規化
- `:upper-string`: 大文字化
- `:lower-string`: 小文字化
- `(:split sep)`: 文字列を区切りで分割
- `(:join sep)`: `sequence` を区切りで連結
- `(:or &rest rules)`: 最初に成功した parser を採用
  - 左から順に parser を試し、最初に成功した結果を返す
  - 全て失敗した場合は失敗
  - 例: `(:or :integer :string)` に `"10"` を渡すと `10` を返す
- `(:and &rest rules)`: 前から順に parser を適用
  - 左から順に parser を試し、全て成功したら結果を返す
  - いずれかに失敗した場合は失敗
  - 例: `(:and :integer :string)` に `"10"` を渡すと `"10"` を返す
- `(:not rule)`: 指定 parser が成功したら失敗、失敗したら元値で成功
  - `rule` が成功したら失敗
  - `rule` が失敗したら「元の値」で成功
  - 例: `(:not :integer)` に `"abc"` を渡すと成功して `"abc"` を返す
  - 例: `(:not :integer)` に `"10"` を渡すと失敗
- `(:chain &rest rules)`: `:and` 同様に前から順に parser を適用
- `(:list &rest rules)`: `sequence` を `list` に変換し、 `rules` で要素単位でパース
- `(:map rule)`: `sequence` の全要素に同一 parser を適用

数値パーサーは10進表記を受け付けます。`:float` と `:number` は `1.25` や `-1.25e+2` を浮動小数に変換します。指数マーカーのない小数や `e` 指数では単精度を使い、`s`、`f`、`d`、`l` で精度を指定できます。前後の空白を許容する場合は、数値パーサーの前に `:trim` を指定します。

要素ルールを指定しない `:list` パーサーは、空のシーケンスを空リスト（`nil`）に変換します。

## ルールの簡単な使用例

### Validator 例

```lisp
;; :required
(list-validate:validate "x" '(:required)) ; => "x"
;; :pass
(list-validate:validate nil '(:pass)) ; => NIL
;; :optional
(list-validate:validate nil '(:optional :integer)) ; => NIL
;; :integer
(list-validate:validate 10 '(:integer)) ; => 10
;; :string
(list-validate:validate "abc" '(:string)) ; => "abc"
;; :number
(list-validate:validate 1.5 '(:number)) ; => 1.5
;; :float
(list-validate:validate 1.5 '(:float)) ; => 1.5
;; :null
(list-validate:validate nil '(:null)) ; => NIL
;; :upper-string
(list-validate:validate "ABC" '(:upper-string)) ; => "ABC"
;; :lower-string
(list-validate:validate "abc" '(:lower-string)) ; => "abc"
;; (:or ...)
(list-validate:validate 10 '((:or :integer :string))) ; => 10
;; (:and ...)
(list-validate:validate 10 '((:and :required :integer))) ; => 10
;; (:not ...)
(list-validate:validate "abc" '((:not :integer))) ; => "abc"
;; (:min n)
(list-validate:validate 10 '((:min 5))) ; => 10
;; (:max n)
(list-validate:validate 10 '((:max 20))) ; => 10
;; (:between a b)
(list-validate:validate 10 '((:between 1 20))) ; => 10
;; (:min-length n)
(list-validate:validate "abcd" '((:min-length 3))) ; => "abcd"
;; (:length n)
(list-validate:validate "abcd" '((:length 4))) ; => "abcd"
;; (:max-length n)
(list-validate:validate #(1 2 3) '((:max-length 3))) ; => #(1 2 3)
;; (:one-of values)
(list-validate:validate :draft '((:one-of (:draft :published)))) ; => :DRAFT
;; (:list ...)
(list-validate:validate '(1 "a") '((:list :integer :string))) ; => (1 "a")
;; (:alist ...)
(list-validate:validate '((:id . 10) ("name" . "alice"))
                        '((:alist :id :integer "name" :string)))
;; => ((:ID . 10) ("name" . "alice"))
;; (:plist ...)
(list-validate:validate '(:id 10 "name" "alice")
                        '((:plist :id :integer "name" :string)))
;; => (:ID 10 "name" "alice")
```

### Parser 例

```lisp
;; :identity
(list-validate:parse "x" '(:identity)) ; => "x"
;; :drop
(list-validate:parse "x" '(:drop)) ; => NIL
;; (:default x)
(list-validate:parse nil '((:default "fallback"))) ; => "fallback"
;; :integer
(list-validate:parse "10" '(:integer)) ; => 10
;; :float
(list-validate:parse "1.5" '(:float)) ; => 1.5
;; :number
(list-validate:parse "2.5" '(:number)) ; => 2.5
;; :boolean
(list-validate:parse "true" '(:boolean)) ; => T
;; :keyword
(list-validate:parse "name" '(:keyword)) ; => :NAME
;; :symbol
(list-validate:parse "name" '(:symbol)) ; => NAME
;; :string
(list-validate:parse 123 '(:string)) ; => "123"
;; :trim
(list-validate:parse "  abc  " '(:trim)) ; => "abc"
;; :null-if-empty
(list-validate:parse "   " '(:null-if-empty)) ; => NIL
;; :upper-string
(list-validate:parse "abC" '(:upper-string)) ; => "ABC"
;; :lower-string
(list-validate:parse "AbC" '(:lower-string)) ; => "abc"
;; (:split sep)
(list-validate:parse "a,b,c" '((:split ","))) ; => ("a" "b" "c")
;; (:join sep)
(list-validate:parse '("a" "b" "c") '((:join "-"))) ; => "a-b-c"
;; (:or ...)
(list-validate:parse "10" '((:or :integer :string))) ; => 10
;; (:and ...)
(list-validate:parse "10" '((:and :integer :string))) ; => "10"
;; (:chain ...)
(list-validate:parse " 10 " '((:chain :trim :integer))) ; => 10
;; (:not ...)
(list-validate:parse "abc" '((:not :integer))) ; => "abc"
;; (:list ...)
(list-validate:parse '("10" "a") '((:list :integer :string))) ; => (10 "a")
;; (:map ...)
(list-validate:parse #("1" "2" "3") '((:map :integer))) ; => (1 2 3)
```

## エラー条件

フィールドがない場合、`*-field` リーダーは `nil` を返し、エラーメッセージには値とルールが表示されます。

- `list-validate:validation-error`
  - reader: `validation-error-field`, `validation-error-value`, `validation-error-rules`
- `list-validate:validation-parse-error`
  - reader: `validation-parse-error-field`, `validation-parse-error-value`, `validation-parse-error-rules`

## ライセンス

`CC0-1.0`
