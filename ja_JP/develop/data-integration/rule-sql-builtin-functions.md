---
description: "EMQXのルールSQL関数のシグネチャ、制約、バージョン境界、変換例を参照できます。"
---

# 組み込みSQL関数

これらの関数はルールSQL式内で使用し、選択したフィールドの変換やメッセージのフィルタリングに利用します。シグネチャ、制約、バージョン境界、例はタスク別に分類されています：

- [数学関数](#mathematical-functions)
- [データ型判定関数](#data-type-judgment-functions)
- [データ型変換関数](#data-type-conversion-functions)
- [文字列操作関数](#string-operation-functions)
- [マップ操作関数](#map-operation-functions)
- [配列操作関数](#array-operation-functions)
- [ハッシュ関数](#hashing-functions)
- [圧縮・解凍関数](#compression-and-decompression-functions)
- [ビット操作関数](#bit-operation-functions)
- [ビット列操作関数](#bit-sequence-operation-functions)
- [エンコード・デコード関数](#encoding-and-decoding-functions)
- [日時変換関数](#date-and-time-conversion-functions)
- [UUID関数](#uuid-functions)
- [システム関数](#system-function)
- [条件関数](#conditional-functions)

ルールSQLから独自関数を呼び出すには、[ルールSQLユーザー定義関数（UDF）プラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-rule-udf.md)を使用してください。

関数シグネチャは `name(argument: type) -> return type` の形式で読みます。縦棒は複数の型を受け入れることを示します：

```text
FuncName(Arg 1: Type 1 | ..., ...) -> Type 1 | ...
```

例えば、`acos(X: integer | float) -> float` は引数 `X` のデータ型が整数または浮動小数点数であり、戻り値のデータ型は浮動小数点数であることを意味します。

指定された引数が定められた範囲を超えるか、サポートされていないデータ型を使用すると、現在のSQL実行が失敗し、失敗回数が1増加します。

::: tip 注意

1. 一部のエスケープシーケンスは使用時にアンエスケープが必要です。詳細は[unescape関数](#unescapestring-string---string)を参照してください。
2. EMQX 5.0以降、複雑なデータ変換に[jq構文](https://jqlang.org/manual/)もサポートしています。詳細は[jq関数](rule-sql-jq.md)を参照してください。

:::

## 数学関数

EMQXは幅広い数学関数をサポートしています：

- 三角関数・双曲線関数：sin, cos, tan, asin, acos, atan, sinh, cosh, tanh, asinh, acosh, atanh
- 数値関数：abs, ceil, floor, round, sqrt, fmod
- 指数・対数関数：exp, power, log, log10, log2

<a id="absx-integer---integer"></a>

### abs(X: integer) -> integer

整数 `X` の絶対値を返します。例：

```text
abs(-12) = 12
```

::: tip 注意

この関数は整数を受け入れます。浮動小数点数を渡すとSQL関数引数エラーになります。

:::

<a id="acosx-integer-float---float"></a>

### acos(X: integer | float) -> float

`X` のアークコサインをラジアンで返します。`X` の範囲は `[-1, 1]` です。例：

```text
acos(0.5) = 1.0471975511965976
```

<a id="acoshx-integer-float---float"></a>

### acosh(X: integer | float) -> float

`X` の双曲線アークコサインをラジアンで返します。`X` は1以上でなければなりません。例：

```text
acosh(1.5) = 0.9624236501192069
```

<a id="asinx-integer-float---float"></a>

### asin(X: integer | float) -> float

`X` のアークサインをラジアンで返します。`X` の範囲は `[-1, 1]` です。例：

```text
asin(0.5) = 0.5235987755982988
```

<a id="asinhx-integer-float---float"></a>

### asinh(X: integer | float) -> float

`X` の双曲線アークサインを返します。例：

```text
asinh(0.5) = 0.48121182505960347
```

<a id="atanx-integer-float---float"></a>

### atan(X: integer | float) -> float

`X` のアークタンジェントをラジアンで返します。例：

```text
atan(0.5) = 0.46364760900080615
```

<a id="atanhx-integer-float---float"></a>

### atanh(X: integer | float) -> float

`X` の双曲線アークタンジェントを返します。`X` の範囲は `(-1, 1)` です。例：

```text
atanh(0.5) = 0.5493061443340549
```

<a id="ceilx-integer-float---integer"></a>

### ceil(X: integer | float) -> integer

`X` 以上の最小の整数に切り上げます。例：

```text
ceil(0.8) = 1
```

<a id="cosx-integer-float---float"></a>

### cos(X: integer | float) -> float

角度 `X`（ラジアン）のコサインを返します。例：

```text
cos(0.5) = 0.8775825618903728
```

<a id="coshx-integer-float---float"></a>

### cosh(X: integer | float) -> float

`X` の双曲線コサインを返します。例：

```text
cosh(0.5) = 1.1276259652063807
```

<a id="expx-integer-float---float"></a>

### exp(X: integer | float) -> float

自然対数の底 `e` の `X` 乗を返します。例：

```text
exp(1) = 2.718281828459045
```

<a id="floorx-integer-float---integer"></a>

### floor(X: integer | float) -> integer

`X` 以下の最大の整数を返します。例：

```text
floor(3.6) = 3
```

<a id="fmodx-integer-float-y-integer-float---float"></a>

### fmod(X: integer | float, Y: integer | float) -> float

`X` を `Y` で割った余りを浮動小数点数で返します。例：

```text
fmod(6.5, 2.5) = 1.5
```

<a id="logx-integer-float---float"></a>

### log(X: integer | float) -> float

`X` の自然対数を返します。`X` は0より大きい必要があります。例：

```text
log(7.38905609893065) = 2.0
```

<a id="log10x-integer-float---float"></a>

### log10(X: integer | float) -> float

`X` の常用対数（底10）を返します。`X` は0より大きい必要があります。例：

```text
log10(100) = 2.0
```

<a id="log2x-integer-float---float"></a>

### log2(X: integer | float) -> float

`X` の底2の対数を返します。`X` は0より大きい必要があります。例：

```text
log2(8) = 3.0
log2(8.5) = 3.0874628412503395
```

<a id="roundx-integer-float---integer"></a>

### round(X: integer | float) -> integer

`X` を最も近い整数に丸めます。例：

```text
round(4.5) = 5
```

<a id="powerx-integer-float-y-integer-float---float"></a>

### power(X: integer | float, Y: integer | float) -> float

`X` の `Y` 乗を返します。例：

```text
power(2, 3) = 8.0
```

### random() -> float

`[0, 1)` の範囲のランダムな浮動小数点数を返します。例：

```text
random() = 0.5400050092601868
```

<a id="sinx-integer-float---float"></a>

### sin(X: integer | float) -> float

角度 `X`（ラジアン）のサインを返します。例：

```text
sin(0.5) = 0.479425538604203
```

<a id="sinhx-integer-float---float"></a>

### sinh(X: integer | float) -> float

`X` の双曲線サインを返します。例：

```text
sinh(0.5) = 0.5210953054937474
```

<a id="sqrtx-integer-float---float"></a>

### sqrt(X: integer | float) -> float

`X` の平方根を返します。例：

```text
sqrt(9) = 3.0
```

<a id="tanx-integer-float---float"></a>

### tan(X: integer | float) -> float

角度 `X`（ラジアン）のタンジェントを返します。例：

```text
tan(0.5) = 0.5463024898437905
```

<a id="tanhx-integer-float---float"></a>

### tanh(X: integer | float) -> float

`X` の双曲線タンジェントを返します。例：

```text
tanh(0.5) = 0.46211715726000974
```

## データ型判定関数

データ型判定関数は指定したフィールドのデータ型を判定し、指定した型に合致するかを真偽値で示します。

<a id="is_arrayterm-any---boolean"></a>

### is_array(Term: any) -> boolean

> 'any' はすべてのデータ型を意味します。

`Term` が配列型かどうかを判定します。例：

```text
is_array([1, 2]) = true
is_array(json_decode('[{"value": 1}]')) = true
is_array(json_decode('{"value": 1}')) = false
is_array(0.5) = false
is_array('[1, 2]') = false
```

<a id="is_boolterm-any---boolean"></a>

### is_bool(Term: any) -> boolean

`Term` がブール型かどうかを判定します。例：

```text
is_bool(true) = true
is_bool(false) = false
is_bool('true') = false
```

<a id="is_floatterm-any---boolean"></a>

### is_float(Term: any) -> boolean

`Term` が浮動小数点型かどうかを判定します。例：

```text
is_float(123.4) = true
is_float(123) = false
```

<a id="is_intterm-any---boolean"></a>

### is_int(Term: any) -> boolean

`Term` が整数型かどうかを判定します。例：

```text
is_int(123) = true
is_int(123.4) = false
```

<a id="is_mapterm-any---boolean"></a>

### is_map(Term: any) -> boolean

`Term` がマップ型かどうかを判定します。例：

```text
is_map(json_decode('{"value": 1}')) = true
is_map(json_decode('[{"value": 1}]')) = false
```

<a id="is_nullterm-any---boolean"></a>

### is_null(Term: any) -> boolean

変数 `Term` が未定義かどうかを判定します。  
この関数は変数に値が割り当てられているかを判定しますが、値がJSONの `null` であっても未定義とはみなしません。

例：

```sql
is_null(this_is_an_unassigned_variable) = true
is_null(map_get('b', json_decode('{"a": 1}'))) = true
is_null(map_get('b', json_decode('{"b": null}'))) = false
```

<a id="is_null_varterm-any---boolean"></a>

### is_null_var(Term: any) -> boolean

変数 `Term` が未定義または `null` かどうかを判定します。例：

```sql
is_null_var(this_is_an_unassigned_variable) = true
is_null_var(map_get('b', json_decode('{"a": 1}'))) = true
is_null_var(map_get('b', json_decode('{"b": null}'))) = true
```

<a id="is_not_null_varterm-any---boolean"></a>

### is_not_null_var(Term: any) -> boolean

`is_null_var` の逆で、変数 `Term` が定義されており、かつ `null` でないかを判定します。

<a id="is_numterm-any---boolean"></a>

### is_num(Term: any) -> boolean

`Term` が整数型または浮動小数点型かどうかを判定します。例：

```text
is_num(123) = true
is_num(123.4) = true
is_num('123') = false
```

<a id="is_strterm-any---boolean"></a>

### is_str(Term: any) -> boolean

`Term` が文字列型かどうかを判定します。例：

```text
is_str('123') = true
is_str(123) = false
```

<a id="is_emptyarray-or-map---boolean"></a>

### is_empty(Array or Map) -> boolean

`Array` または `Map` が空かどうかを判定します。例：

```text
is_empty(json_decode('{}')) = true
is_empty('{}') = true
is_empty('{"key" : 1}') = false
is_empty(map_get('key', '{"key" : []}')) = true
is_empty(map_get('key', '{"key" : [1]}')) = false
```

## データ型変換関数

<a id="boolterm-boolean-integer-string---boolean"></a>

### bool(Term: boolean | integer | string) -> boolean

`Term` をブール型に変換します。`Term` はブール型、0または1の整数型、または文字列型の `true` と `false` のみ許容されます。

例：

```text
# 正しい例
bool(true) = true
bool(0) = false
bool('false') = false

# 誤った例
bool(20)
bool('True')
```

<a id="floatterm-float-integer-string---float"></a>

### float(Term: float | integer | string) -> float

`Term` を浮動小数点数に変換します。

`Term` が文字列の場合、科学的記数法も使用可能です。例：`float('3.14e4')`。浮動小数点数は最大16桁の有効数字をサポートします。文字列で表現された浮動小数点数の有効数字が16桁を超えると、変換時に丸め誤差が発生する可能性があります。

例：

```text
float(20) = 20.0

float('3.14') = 3.14
float('3.14e4') = 31400
float('3.14e+4') = 31400
float('3.14e-4') = 0.000314
float('3.14E-4') = 0.000314

# 有効数字が16桁を超えると丸め誤差により異なる入力が同じ出力になる場合があります。
float('0.12345678901234566') = 0.12345678901234566
float('0.12345678901234567') = 0.12345678901234566
```

<a id="floatterm-float-integer-string-decimals-integer---float"></a>

### float(Term: float | integer | string, Decimals: integer) -> float

`Term` を小数点以下最大 `Decimals` 桁の浮動小数点数に変換します。`Decimals` の範囲は `(0, 253]` です。その他の動作は `float/1` と同じです。例：

```text
float('3.1415926', 3) = 3.142
float('0.000012345', 5) = 0.00001
```

<a id="float2strfloat-float-decimals-integer---string"></a>

### float2str(Float: float, Decimals: integer) -> string

浮動小数点数 `Float` を文字列に変換します。小数点以下最大 `Decimals` 桁を含み、末尾のゼロは切り捨てられます。`Decimals` の範囲は `[0, 253]` です。`Float` の有効数字が16桁を超えると変換時に丸め誤差が発生する可能性があります。

コンピュータ上で浮動小数点数は正確に保存できないため、`Decimals` が `Float` の小数桁数（先行ゼロ含む）より大きい場合、`float2str` は `Float` の2進近似の10進表現を返すことがあります。

例：

```text
float2str(0.1, 5) = '0.1'
float2str(0.1, 20) = '0.10000000000000000555'
float2str(0.1, 25) = '0.1000000000000000055511151'
float2str(0.00000000001, 20) = '0.00000000001'

# 末尾のゼロは切り捨てられます
float2str(0.100001, 5) = '0.1'

# 有効数字が16桁を超えると丸め誤差により異なる入力が同じ出力になる場合があります。
float2str(123456789.01234565, 8) = '123456789.01234566'
float2str(123456789.01234566, 8) = '123456789.01234566'
```

<a id="intterm-boolean-float-integer-string---integer"></a>

### int(Term: boolean | float | integer | string) -> integer

`Term` を整数に変換します。

- `Term` がブール型の場合、`true` は1、`false` は0に変換されます。
- `Term` が浮動小数点型の場合、`Term` は切り捨てられて `Term` 以下の最大の整数に変換されます。
- `Term` が文字列の場合、少なくとも1つの数字を含み、先頭に1文字の `+` または `-` を付けられ、先頭のゼロは無視されます。数学的表記もサポートします。
- `Term` が整数の場合、そのまま返されます。

例：

```text
# 正しい例
int(true) = 1
int(3.14) = 3
int(-3.14) = -4
int('-100') = -100
int('+200') = 200
int('0010') = 10
int('3.1415e2') = 314
int(substr('Number 100', 7)) = 100

# 誤った例
int('-100+200')
int('Number 100')
```

<a id="strterm-any---string"></a>

### str(Term: any) -> string

任意の型の `Term` を文字列に変換します。

`Term` がマップまたは配列の場合、`str` 関数は `Term` をJSONエンコードしようとします。

`Term` が浮動小数点数の場合、`str` 関数は末尾のゼロを切り捨てた対応する文字列を返します。返される文字列は小数点以下最大10桁まで保持します。より多くの小数桁を返すには `float2str` 関数を使用してください。

例：

```text
str(100) = '100'
str(nth(1, json_decode('[false]'))) = 'false'
str(json_decode('{"msg": "hello"}')) = '{"msg":"hello"}'
str(json_decode('[{"msg": "hello"}]')) = '[{"msg":"hello"}]'

# 末尾のゼロは切り捨てられます
# 小数点以下最大10桁を保持
str(0.30000000040) = '0.3000000004'
str(0.30000000004) = '0.3'

# 小数点以下10桁で丸め
# 10桁目以降で丸め
str(3.14159265359) = '3.1415926536'
str(0.000000314159265359) = '0.0000003142'
```

<a id="str_utf8term-any---string"></a>

### str_utf8(Term: any) -> string

任意の `Term` をUTF-8エンコードされた文字列に変換します。

動作は他の点で `str(Any)` と同一です。

```text
str_utf8(100) = '100'
str_utf8(nth(1, json_decode('[false]'))) = 'false'
str_utf8(json_decode('{"msg": "hello"}')) = '{"msg":"hello"}'
str_utf8(json_decode('[{"msg": "hello"}]')) = '[{"msg":"hello"}]'

# 末尾のゼロは切り捨てられます
# 小数点以下最大10桁を保持
str_utf8(0.30000000040) = '0.3000000004'
str_utf8(0.30000000004) = '0.3'

# 小数点以下10桁で丸め
# 10桁目以降で丸め
str_utf8(3.14159265359) = '3.1415926536'
str_utf8(0.000000314159265359) = '0.0000003142'
```

<a id="str_utf16_leterm-any---binary"></a>

### str_utf16_le(Term: any) -> binary

任意の `Term` をUTF-16リトルエンディアンエンコードされたバイナリ文字列に変換します。

::: tip 注意

UTF-16リトルエンディアンエンコード文字列はJSONオブジェクトで正しく表示されない場合があります。EMQXでは通常バイナリデータとして扱われます。読みやすい16進数文字列に変換するには `bin2hexstr` 関数を使用してください。  
このエンコードはMicrosoft SQL Serverなど、リトルエンディアンUTF-16を使用するシステムで一般的です。

:::

```text
# Unicodeの `h`：
# |                          h(\u68)                              |
# | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 1 | 1 | 0 | 1 | 0 | 0 | 0 | (ビッグエンディアン)
# |              0x00             |              0x68             |
# | 0 | 1 | 1 | 0 | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | (リトルエンディアン)
# |              0x68             |              0x00             |
str_utf16_le('h') = 'h\u0000'

bin2hexstr(str_utf16_le('hello')) = '680065006C006C006F00'
```

## 文字列操作関数

文字列関数は大文字・小文字変換、空白除去、部分文字列抽出、置換、エスケープ／アンエスケープなどに使用します。

<a id="asciichar-string---integer"></a>

### ascii(Char: string) -> integer

文字 `Char` に対応するASCIIコードを返します。`Char` が複数文字の場合、最初の文字のコードのみ返します。例：

```text
ascii('a') = 97
ascii('abc') = 97
```

<a id="concatstr1-string-str2-string---string"></a>

### concat(Str1: string, Str2: string) -> string

`Str1` と `Str2` を連結して1つの文字列にします。例：

```text
concat('Name:', 'John') = 'Name:John'
```

<a id="findstring-string-searchpattern-string---string"></a>

### find(String: string, SearchPattern: string) -> string

`String` 内の部分文字列 `SearchPattern` を検索し、`SearchPattern` より前の内容を削除して残りの文字列を返します。`SearchPattern` が見つからない場合は空文字列を返します。この関数は `find(String, SearchPattern, 'leading')` と同等です。

例：

```text
find('..., Value: 1.2', 'Value:') = 'Value: 1.2'
find('..., Value: 1.2', 'Data') = ''
```

<a id="findstring-string-searchpattern-string-direction-string---string"></a>

### find(String: string, SearchPattern: string, Direction: string) -> string

`find/2` と同様ですが、`Direction` で検索方向を指定できます。例：

```text
find('Front, Middle, End', ', ', 'leading') = ', Middle, End'
find('Front, Middle, End', ', ', 'trailing') = ', End'
```

<a id="join_to_stringsep-string-array-array---string"></a>

### join_to_string(Sep: string, Array: array) -> string

`Array` の要素を区切り文字 `Sep` で連結して1つの文字列にします。例：

```text
join_to_string(', ', ['a', 'b', 'c']) = 'a, b, c'
```

<a id="lowerstring-string---string"></a>

### lower(String: string) -> string

文字列 `String` の大文字を小文字に変換します。例：

```text
lower('Hello') = 'hello'
```

<a id="ltrimstring-string---string"></a>

### ltrim(String: string) -> string

`trim/1` と同様ですが、文字列 `String` の先頭の空白文字のみを削除します。例：

```text
ltrim('\t  hello  \n') = 'hello  \n'
ltrim('\t  hello \r\n') = 'hello  \r\n'
```

<a id="padstring-string-length-integer---string"></a>

### pad(String: string, Length: integer) -> string

`String` の末尾にスペースを追加して指定長さにパディングします。例：

```text
pad('hello', 8) = 'hello   '
```

<a id="padstring-string-length-integer-direction-string---string"></a>

### pad(String: string, Length: integer, Direction: string) -> string

`pad/2` と同様ですが、`Direction` でパディング方向を指定できます。`leading` は先頭にスペースを追加、`trailing` は末尾に追加、`both` は前後に追加します。

`both` 指定で追加するスペース数が奇数の場合は最後のスペースが末尾に追加されます。

例：

```text
pad('hello', 8, 'leading') = '   hello'
pad('hello', 8, 'trailing') = 'hello   '
pad('hello', 8, 'both') = ' hello  '
```

<a id="padstring-string-length-integer-direction-string-char-string---string"></a>

### pad(String: string, Length: integer, Direction: string, Char: string) -> string

`pad/3` と同様ですが、指定したグラフェムクラスタ `Char` でパディングします。

ルールエンジンは `Char` が合法なグラフェムクラスタかをチェックしないため、`Char` の文字数に関わらず1文字長として処理されます。例：

```text
pad('hello', 8, 'trailing', '!') = 'hello!!!'
pad('hello', 8, 'trailing', '\r\n') = 'hello\r\n\r\n\r\n'
pad('hello', 8, 'trailing', 'abc') = 'helloabcabcabc'
```

<a id="regex_matchstring-string-expression-string---boolean"></a>

### regex_match(String: string, Expression: string) -> boolean

文字列 `String` が正規表現 `Expression` にマッチするか判定します。例：

```text
regex_match('123', '^\d+$') = true
regex_match('a23', '^\d+$') = false
```

<a id="regex_replacestring-string-expression-string-replacement-string---string"></a>

### regex_replace(String: string, Expression: string, Replacement: string) -> string

正規表現 `Expression` にマッチした部分を文字列 `Replacement` で置換します。マッチしない場合は元の文字列を返します。例：

```text
regex_replace('hello 123', '\d+', 'world') = 'hello world'
regex_replace('a;b; c', ';\s*', ',') = 'a,b,c'
```

<a id="regex_extractstring-string-expression-string---string"></a>

### regex_extract(String: string, Expression: string) -> [string]

::: tip 注意

この関数はEMQX v5.7.1以降で利用可能です。

:::

正規表現パターンのキャプチャグループを非グローバルに検索します。完全一致部分は除き、キャプチャされた部分文字列のリストを返します。マッチしない場合やキャプチャがない場合は空リストを返します。

例：

```text
regex_extract('Number: 12345', '(\d+)') -> ['12345']
regex_extract('Hello, world!', '(\w+).*\s(\w+)') -> ['Hello', 'world']
regex_extract('No numbers here!', '(\d+)') -> []
regex_extract('Date: 2021-05-20', '(\d{4})-(\d{2})-(\d{2})') -> ['2021', '05', '20']
```

<a id="replacestring-string-searchpattern-string-replacement-string---string"></a>

### replace(String: string, SearchPattern: string, Replacement: string) -> string

`String` 内のすべての `SearchPattern` を `Replacement` に置換します。例：

```text
replace('ab..cd..ef', '..', '**') = 'ab**cd**ef'
replace('ab..cd..ef', '..', '') = 'abcdef'
```

<a id="replacestring-string-searchpattern-string-replacement-string-where-string---string"></a>

### replace(String: string, SearchPattern: string, Replacement: string, Where: string) -> string

`String` 内の `SearchPattern` を `Replacement` に置換します。

`Where` は以下の値を取ります：

- `all`: すべての `SearchPattern` を置換（`replace/3` と同等）
- `leading`: 先頭の `SearchPattern` のみ置換
- `trailing`: 末尾の `SearchPattern` のみ置換

例：

```text
replace('ab..cd..ef', '..', '**', 'all') = 'ab**cd**ef'
replace('ab..cd..ef', '..', '**', 'leading') = 'ab**cd..ef'
replace('ab..cd..ef', '..', '**', 'trailing') = 'ab..cd**ef'
```

<a id="reversestring-string---string"></a>

### reverse(String: string) -> string

文字列を逆順にします。例：

```text
reverse('hello') = 'olleh'
```

<a id="rm_prefixstring-string-prefix-string---string"></a>

### rm_prefix(String: string, Prefix: string) -> string

文字列 `String` の先頭から `Prefix` を削除します。`String` が `Prefix` で始まらない場合は元の文字列を返します。例：

```text
rm_prefix('foo/bar', 'foo/') = 'bar'
rm_prefix('foo/bar', 'xxx/') = 'foo/bar'
```

<a id="rtrimstring-string---string"></a>

### rtrim(String: string) -> string

`trim/1` と同様ですが、文字列 `String` の末尾の空白文字のみを削除します。例：

```text
rtrim('\t  hello  \n') = '\t  hello'
rtrim('\t  hello \r\n') = '\t  hello'
```

<a id="splitstring-string-separator-string---array"></a>

### split(String: string, Separator: string) -> array

`String` を区切り文字 `Separator` で分割し、部分文字列の配列を返します。

連続する複数の区切り文字は1つとして扱われません。そのため分割結果に空文字列が含まれる場合があります。`split/2` はデフォルトで結果をトリムし空文字列を除外します。空文字列を残したい場合は `split(String, Separator, 'notrim')` を使用してください。

区切り文字は複数文字でも構い、まとめて1つとして扱われます。複数の区切り文字を同時に指定したい場合は `tokens` 関数を使用してください。

例：

```text
split('a;', ';') = ['a']
split('a;b;c', ';') = ['a', 'b', 'c']
split('a;;b;;c', ';') = ['a', 'b', 'c']

# Howell Wiseの前のスペースに注意
split('Sienna Blake; Howell Wise', ';') = ['Sienna Blake', ' Howell Wise']
split('Sienna Blake; Howell Wise', '; ') = ['Sienna Blake', 'Howell Wise']
```

<a id="splitstring-string-separator-string-option-string---array"></a>

### split(String: string, Separator: string, Option: string) -> array

`split/2` と同様ですが、`Option` で処理する区切り文字の位置や空文字列の返却有無を指定できます。

`Option` の値：

- `notrim`: 文字列内のすべての区切り文字を処理し、空文字列を含む結果を返す
- `leading`: 先頭の区切り文字のみ処理し、空文字列を含まない結果を返す
- `leading_notrim`: 先頭の区切り文字のみ処理し、空文字列を含む結果を返す
- `trailing`: 末尾の区切り文字のみ処理し、空文字列を含まない結果を返す
- `trailing_notrim`: 末尾の区切り文字のみ処理し、空文字列を含む結果を返す

例：

```text
split('a;;b;;c', ';', 'notrim') = ['a', '', 'b', '', 'c']
split('a;b;c', ';', 'leading') = ['a', 'b;c']
split('a;b;c', ';', 'trailing') = ['a;b', 'c']
split(';a;b;c', ';', 'leading_notrim') = ['', 'a;b;c']
split('a;b;c;', ';', 'trailing_notrim') = ['a;b;c', '']
```

<a id="sprintfformat---string"></a>

### sprintf(Format, ...) -> string

`Format` に従って書式化された文字列を返します。`Format` 文字列は通常文字と書式制御シーケンスを含みます。

制御シーケンスの形式は一般的に `~F.P.PadModC` です。

文字 `C` は制御シーケンスの種類を決定し、唯一必須のフィールドです。`F`, `P`, `Pad`, `Mod` はすべて省略可能です。詳細は <https://www.erlang.org/doc/apps/stdlib/io.html#fwrite-1> を参照してください。

例：

```text
sprintf('hello, ~s!', 'steve') = 'hello, steve!'
sprintf('count: ~p~n', 100) = 'count: 100\n'
```

<a id="strlenstring-string---integer"></a>

### strlen(String: string) -> integer

`String` の長さを返します。例：

```text
strlen('hello') = 5
strlen('hello\n') = 6
```

<a id="substrstring-string-start-integer---string"></a>

### substr(String: string, Start: integer) -> string

`String` の位置 `Start` から末尾までの部分文字列を返します。文字列の添字は0から始まり、例えば "hello" の位置0は "h" です。例：

```text
substr('hello', 0) = 'hello'
substr('hello world', 6) = 'world'
```

<a id="substrstring-string-start-integer-length-integer---string"></a>

### substr(String: string, Start: integer, Length: integer) -> string

`String` の位置 `Start` から最大長さ `Length` の部分文字列を返します。添字は0から始まります。例：

```text
substr('hello world!', 6, 5) = 'world'
```

<a id="tokensstring-string-separatorlist-string---array"></a>

### tokens(String: string, SeparatorList: string) -> array

`String` を `SeparatorList` に含まれる文字で分割し、部分文字列のリストを返します。

連続する複数の区切り文字は1つとして扱われるため、空文字列は発生しません。

例：

```text
tokens('a,b;c,d', ',;') = ['a', 'b', 'c', 'd']
tokens('a;;b', ';') = ['a', 'b']
```

<a id="tokensstring-string-separatorliststring-nocrlf-string---array"></a>

### tokens(String: string, SeparatorList:string, NoCRLF: string) -> array

`tokens/2` と同様ですが、`NoCRLF` に `nocrlf` を指定するとキャリッジリターンと改行も同時に分割します。例：

```text
tokens('a\rb\nc\r\nd', ';', 'nocrlf') = ['a', 'b', 'c', 'd']
```

<a id="trimstring-string---string"></a>

### trim(String: string) -> string

`String` の先頭と末尾から空白文字（スペース、タブ、フォームフィード、改行など）を削除します。`\r\n` はUnicode標準でグラフェムクラスタとして扱われるため、`\r\n` はまとめて削除されます。例：

```text
trim('\t  hello  \n') = 'hello'
trim('\t  hello \r\n') = 'hello'
```

<a id="unescapestring-string---string"></a>

### unescape(String: string) -> string

エスケープシーケンスを元の文字に戻します。SQLでエスケープシーケンスを使う場合は、適切に処理するためにこの関数でアンエスケープしてください。

::: tip 注意

この関数はEMQX v5.7.0以降で利用可能です。

:::

例えば、ペイロードが改行区切りの文字列の場合：

```text
32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3
87.2
12.3
my-device
```

`\n` でペイロードを分割したい場合、以下のSQLは期待通りに動作しません：

```sql
SELECT split(payload, '\n') as device_info FROM 't/#'
```

出力結果：

```json
{
  "device_info": [
    "32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3\n87.2\n12.3\nmy-device"
  ]
}
```

`unescape` 関数で `\n` をアンエスケープすると期待通りの結果が得られます：

```sql
SELECT split(payload, unescape('\n')) as device_info FROM 't/#'
```

出力結果：

```json
{
  "device_info": [
    "32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3",
    "87.2",
    "12.3",
    "my-device"
  ]
}
```

**unescape関数がサポートするエスケープシーケンス：**

- 標準Cエスケープシーケンス：

  - `\n`：改行（LF）
  - `\t`：水平タブ（HT）
  - `\r`：復帰（CR）
  - `\b`：バックスペース（BS）
  - `\f`：フォームフィード（FF）
  - `\v`：垂直タブ（VT）
  - `\'`：シングルクォート（'）
  - `\"`：ダブルクォート（"）
  - `\\`：バックスラッシュ（\）
  - `\?`：疑問符（?）
  - `\a`：アラート（ベル、BEL）

- 16進エスケープコード：

  - `\xH...`：`H...` は1文字以上の16進数（0-9, A-F, a-f）で、任意のutf32文字をエンコード可能。

認識されないエスケープシーケンスや無効なUnicode文字を形成する16進エスケープは例外をスローします。

<a id="upperstring-string---string"></a>

### upper(String: string) -> string

`String` の小文字を大文字に変換します。例：

```text
upper('hello') = 'HELLO'
```

## マップ操作関数

<a id="map_getkey-string-map-map---any"></a>

### map_get(Key: string, Map: map) -> any

`Map` の指定された `Key` の値を返します。`Key` が存在しない場合は `undefined` を返します。例：

```text
map_get('msg', json_decode('{"msg": "hello"}')) = 'hello'
map_get('data', json_decode('{"msg": "hello"}')) = undefined
```

<a id="map_getkey-string-map-map-default-any---any"></a>

### map_get(Key: string, Map: map, Default: any) -> any

`map_get/2` と同様ですが、`Key` が存在しない場合は指定した `Default` を返します。例：

```text
map_get('data', json_decode('{"msg": "hello"}'), '') = ''
map_get('value', json_decode('{"data": [1.2, 1.3]}'), []) = []
```

<a id="map_keysmap-map---array"></a>

### map_keys(Map: map) -> array

`Map` のすべてのキーの配列を返します。例：

```text
map_keys(json_decode('{"a": 1, "b": 2}')) = ['a', 'b']
```

<a id="maptab_lookuptable-string-key-string-integer---map-undefined"></a>

### maptab_lookup(Table: string, Key: string | integer) -> map | undefined

::: tip 注意

この関数はEMQX 6.1.5以降で利用可能です。EMQX Mapping Tablesプラグインがインストール・起動されている必要があります。

:::

[EMQX Mapping Tablesプラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-maptabs.md)で管理されるマッピングテーブルの行を検索します。テーブルが存在しない、キーが存在しない、キーの型が一致しない場合は `undefined` を返します。

キーの比較は型変換なしの完全一致です。例えば整数キー `50` と文字列キー `'50'` は異なるキーです。

例：

```text
maptab_lookup('signals', 1) = json_decode('{"signal_name":"temperature_c","start_bit":17,"length":8,"type":"integer","signedness":"signed","endian":"big"}')
maptab_lookup('signals', 3) = undefined
```

<a id="maptab_lookuptable-string-key-string-integer-defaultrow-map---map"></a>

### maptab_lookup(Table: string, Key: string | integer, DefaultRow: map) -> map

`maptab_lookup/2` と同様ですが、検索失敗時に指定した `DefaultRow` を返します。`DefaultRow` は `map_new()`, `map_put(...)`, `json_decode('{...}')` で作成してください。

返された行を他の関数の入力に使う場合、その関数が必要とするすべてのフィールドを提供してください。空のデフォルト行（例：`map_new()`）はフィールドが `undefined` のままです。

例：

```text
maptab_lookup('signals', 3, json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')) = json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')
```

<a id="maptab_lookuptable-string-key-string-integer-field-string---any-undefined"></a>

### maptab_lookup(Table: string, Key: string | integer, Field: string) -> any | undefined

一致した行の指定フィールドを検索します。テーブル、キー、フィールドが存在しないか、キーの型が一致しない場合は `undefined` を返します。

例：

```text
maptab_lookup('signals', 1, 'signal_name') = 'temperature_c'
maptab_lookup('signals', 3, 'signal_name') = undefined
```

<a id="maptab_lookuptable-string-key-string-integer-field-string-default-any---any"></a>

### maptab_lookup(Table: string, Key: string | integer, Field: string, Default: any) -> any

`maptab_lookup(Table, Key, Field)` と同様ですが、検索失敗時に指定した `Default` を返します。

例：

```text
maptab_lookup('signals', 3, 'signal_name', 'Unknown') = 'Unknown'
```

`FOREACH` 内で `maptab_lookup` を使う場合、欠損する行のフィールドアクセスに注意してください。例えば `maptab_lookup('signals', item_id)` が `undefined` を返す場合、`subbits` に `sig.start_bit` を渡すとメッセージのSQL実行全体が失敗します。`CASE WHEN is_map(sig)` を使うか完全なデフォルト行を用意してください。

<a id="map_putkey-string-value-any-map-map---map"></a>

### map_put(Key: string, Value: any, Map: map) -> map

`Map` に `Key` と対応する `Value` を挿入し、更新されたマップを返します。元の `Map` に `Key` が存在する場合は古い値を新しい値で置き換えます。例：

```text
map_get('b', map_put('b', 1, json_decode('{"a": 1}'))) = 1
map_get('a', map_put('a', 2, json_decode('{"a": 1}'))) = 2
```

<a id="map_to_redis_hset_argsmap---list"></a>

### map_to_redis_hset_args(Map) -> list

::: tip 注意

この関数はEMQX v5.7.1以降で利用可能です。

:::

マップをRedisの `HSET`（または `HMSET`）コマンド用のフィールド名と値のリストに変換します。

例：`SELECT map_to_redis_hset_args(payload.value) as hset_fields FROM "t/1"` のように使用し、Redisアクションコマンドテンプレートで `HMSET name1 ${hset_fields}` と統合します。

例えば、`payload.value` が `{"a" : 1, "b": 2}` のマップなら、結果は `HMSET name1 b 2 a 1` のようになります。マップ内のフィールド順序は非決定的です。

<a id="map_to_entriesmap-map---array"></a>

### map_to_entries(Map: map) -> array

`Map` を `key` と `value` フィールドを持つオブジェクトの配列に変換します。例：

```text
map_to_entries(json_decode('{"a": 1, "b": 2}')) = [{"key": "a", "value": 1},{"key": "b", "value": 2}]
```

<a id="map_valuesmap-map---array"></a>

### map_values(Map: map) -> array

`Map` のすべての値の配列を返します。例：

```text
map_values(json_decode('{"a": 1, "b": 2}')) = [1, 2]
```

<a id="mgetkey-string-array-map-map---any"></a>

### mget(Key: string | array, Map: map) -> any

`Map` の指定された `Key` の値を返します。`Key` が存在しない場合は `undefined` を返します。配列を使ってネストされたマップから複数のキーの値を一度に取得できます。例：

```text
mget('c', json_decode('{"a": {"b": 1}}')) = undefined
json_encode(mget('a', json_decode('{"a": {"b": 1}}'))) = '{"b": 1}'
mget(['a', 'b'], json_decode('{"a": {"b": 1}}')) = 1
```

<a id="mputkey-string-array-value-any-map-map---map"></a>

### mput(Key: string | array, Value: any, Map: map) -> map

`Map` に `Key` と対応する `Value` を挿入し、更新されたマップを返します。元の `Map` に `Key` が存在する場合は古い値を新しい値で置き換えます。配列を使ってネストされたマップに複数のキーのデータを一度に挿入できます。例：

```text
mget(['a', 'b'], mput(['a', 'b'], 2, json_decode('{"a": {"b": 1}}'))) = 2
mget(['a', 'b'], mput(['a', 'b'], 2, json_decode('{"c": 1}'))) = 2
```

<a id="map_sizemap-map---any"></a>

### map_size(Map: map) -> any

`Map` のキーの数を返します。例：

```text
map_size(json_decode('{}')) = 0
map_size(json_decode('{"msg": "hello"}')) = 1
```

## 配列操作関数

<a id="containsitem-any-array-array---boolean"></a>

### contains(Item: any, Array: array) -> boolean

配列 `Array` が指定された `Item` を含むか判定します。例：

```text
contains(2, [1, 2, 3]) = true
contains(2.3, [1.8, 2.5, 2.0]) = false
contains('John', ['John', 'David']) = true
contains([1, 2], [a, b, [1, 2]]) = true
contains(json_decode('{"a": 1}'), [json_decode('{"a": 1}'), json_decode('{"b": 2}')]) = true
```

<a id="firstarray-array---any"></a>

### first(Array: array) -> any

配列 `Array` の最初の要素を返します。`Array` は空であってはなりません。例：

```text
# 正しい例
first(['John', 'David']) = 'John'

# 誤った例
first([])
```

<a id="lastarray-array---any"></a>

### last(Array: array) -> any

配列 `Array` の最後の要素を返します。`Array` は空であってはなりません。例：

```text
# 正しい例
last(['John', 'David']) = 'David'

# 誤った例
last([])
```

<a id="lengtharray-array---integer"></a>

### length(Array: array) -> integer

配列 `Array` の長さ（要素数）を返します。例：

```text
length([1,2,3,4]) = 4
length([]) = 0
```

<a id="nthn-integer-array-array---any"></a>

### nth(N: integer, Array: array) -> any

`Array` のN番目の要素を返します。`N` は `Array` の長さを超えてはいけません。例：

```text
# 正しい例
nth(1, [1,2,3]) = 1

# 誤った例
nth(0, [1,2,3])
nth(4, [1,2,3])
```

<a id="sublistlength-integer-array-array---any"></a>

### sublist(Length: integer, Array: array) -> any

配列 `Array` の1番目の要素から最大長さ `Length` の部分配列を返します。`Length` が `Array` の長さを超える場合は全配列を返します。例：

```text
sublist(3, [1,2,3,4]) = [1,2,3]
sublist(10, [1,2,3,4]) = [1,2,3,4]
```

<a id="subliststart-integer-length-integer-arrayarray---any"></a>

### sublist(Start: integer, Length: integer, Array:array) -> any

`sublist/2` と同様ですが、`Start` で返す要素の開始位置を指定できます。範囲が `Array` の末尾を超える場合は `Start` から末尾までの要素を返します。例：

```text
sublist(2, 10, [1,2,3,4]) = [2,3,4]
```

## ハッシュ関数

<a id="md5string-string---string"></a>

### md5(String: string) -> string

任意長の文字列 `String` の128ビット固定長MD5ハッシュ値を計算します。ハッシュ値は32桁の16進数文字列で返し、文字は小文字（a〜f）に固定されます。

例：

```text
md5('hello') = '5d41402abc4b2a76b9719d911017c592'
```

<a id="shastring-string---string"></a>

### sha(String: string) -> string

任意長の文字列 `String` の160ビット固定長SHA-1ハッシュ値を計算します。ハッシュ値は40桁の16進数文字列で返し、文字は小文字（a〜f）に固定されます。

例：

```text
sha('hello') = 'aaf4c61ddcc5e8a2dabede0f3b482cd9aea9434d'
```

<a id="sha256string-string---string"></a>

### sha256(String: string) -> string

任意長の文字列 `String` の256ビット固定長SHA-2ハッシュ値を計算します。ハッシュ値は64桁の16進数文字列で返し、文字は小文字（a〜f）に固定されます。

例：

```text
sha256('hello') = '2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824'
```

<a id="hash_to_rangevalue-string-min-integer-max-integer---integer"></a>

### hash_to_range(Value: string, Min: integer, Max: integer) -> integer

この関数はEMQX 6.2.3以降で利用可能です。

SHA-256で `Value` をハッシュ化し、ハッシュ値を `[Min, Max]` の範囲の整数にマッピングします。`Min` は `Max` 以下でなければなりません。

メッセージフィールドから安定したバケットやシャード番号を取得したい場合に便利です。例えば、トピックのセグメントでデバイスを複数のルールやアクションに分散する場合など。

例：

```text
hash_to_range('A_C001', 0, 3) = 0
hash_to_range(nth(2, tokens(topic, '/')), 0, 3)
```

<a id="map_to_rangevalue-integer-string-min-integer-max-integer---integer"></a>

### map_to_range(Value: integer | string, Min: integer, Max: integer) -> integer

この関数はEMQX 6.2.3以降で利用可能です。

`Value` を `[Min, Max]` の範囲の整数にマッピングします。`Min` は `Max` 以下でなければなりません。

`Value` が整数の場合は直接範囲にマッピングし、非空文字列の場合はバイナリ表現を符号なし整数に変換してからマッピングします。

例：

```text
map_to_range(7, 0, 3) = 3
map_to_range('a', 0, 3) = 1
```

## 圧縮・解凍関数

注：バイナリデータは直接JSONエンコードできないため、16進数文字列に変換するには `bin2hexstr` 関数を呼び出してください。

<a id="gunzipdata-binary---binary-string"></a>

### gunzip(Data: binary) -> binary | string

`Data` を解凍します。`Data` はgzヘッダーと末尾のチェックサムを含む必要があります。例：

```text
gunzip(hexstr2bin('1F8B0800000000000013CB48CDC9C9070086A6103605000000')) = 'hello'
```

<a id="gzipdata-binary-string---binary"></a>

### gzip(Data: binary | string) -> binary

DEFLATEアルゴリズムで `Data` を圧縮し、返される圧縮結果はgzヘッダーと末尾のチェックサムを含みます。例：

```text
bin2hexstr(gzip('hello')) = '1F8B0800000000000013CB48CDC9C9070086A6103605000000'
```

<a id="unzipdata-binary---binary-string"></a>

### unzip(Data: binary) -> binary | string

`Data` を解凍します。`Data` はzlibヘッダーと末尾のチェックサムを含まない必要があります。例：

```text
unzip(hexstr2bin('CB48CDC9C90700')) = 'hello'
```

<a id="zipdata-binary-string---binary"></a>

### zip(Data: binary | string) -> binary

DEFLATEアルゴリズムで `Data` を圧縮し、返される圧縮結果はzlibヘッダーと末尾のチェックサムを含みません。例：

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="zip_compressdata-binary-string---binary"></a>

### zip_compress(Data: binary | string) -> binary

DEFLATEアルゴリズムで `Data` を圧縮します。返される圧縮結果はzlibヘッダーと末尾のチェックサムを含みます。例：

```text
bin2hexstr(zip_compress('hello')) = '789CCB48CDC9C90700062C0215'
```

<a id="zip_uncompressdata-binary---binary-string"></a>

### zip_uncompress(Data: binary) -> binary | string

`Data` を解凍します。`Data` はzlibヘッダーと末尾のチェックサムを含む必要があります。例：

```text
zip_uncompress(hexstr2bin('789CCB48CDC9C90700062C0215')) = 'hello'
```

<a id="lz4_compressdata-binary-string---binary"></a>

### lz4_compress(Data: binary | string) -> binary

この関数はEMQX 6.2.3以降で利用可能です。

LZ4フレーム形式で `Data` を圧縮します。例：

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

<a id="lz4_uncompressdata-binary---binary-string"></a>

### lz4_uncompress(Data: binary) -> binary | string

この関数はEMQX 6.2.3以降で利用可能です。

LZ4フレーム形式の `Data` を解凍します。例：

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

## ビット操作関数

<a id="bitandnum1-integer-num2-integer---integer"></a>

### bitand(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのAND結果を返します。入力と出力は符号付き整数です。例：

```text
bitand(10, 8) = 8
bitand(-10, -8) = -16
```

<a id="bitnotnum-integer---integer"></a>

### bitnot(Num: integer) -> integer

`Num` のビットごとの否定結果を返します。入力と出力は符号付き整数です。例：

```text
bitnot(10) = -11
bitnot(-12) = 11
```

<a id="bitslnum-integer-shift-integer---integer"></a>

### bitsl(Num: integer, Shift: integer) -> integer

`Num` を左に `Shift` ビットシフトし、右側を0で埋めます。例：

```text
bitsl(8, 2) = 32
bitsl(-8, 2) = -32
```

<a id="bitsrnum-integer-shift-integer---integer"></a>

### bitsr(Num: integer, Shift: integer) -> integer

`Num` を右に `Shift` ビットシフトし、左側を符号ビットで埋めます（正数は0、負数は1）。例：

```text
bitsr(8, 2) = 2
bitsr(8, 4) = 0
bitsr(-8, 2) = -2
bitsr(-8, 6) = -1
```

<a id="bitornum1-integer-num2-integer---integer"></a>

### bitor(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのOR結果を返します。例：

```text
bitor(10, 8) = 10
bitor(-10, -8) = -2
```

<a id="bitxornum1-integer-num2-integer---integer"></a>

### bitxor(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのXOR結果を返します。例：

```text
bitxor(10, 8) = 2
bitxor(-10, -8) = 14
```

## ビット列操作関数

ルールエンジンはビット列操作関数を提供します。例えば `subbits` はビット列から指定長のビットを抽出し、指定型に変換します。

::: tip 注意

`binary` 型はバイト列を表し、1バイトは8ビットなので、`binary` のビット数は8の倍数です。`bitstring` 型は任意のビット数のビット列を表します。

簡単に言うと、すべての `binary` は `bitstring` ですが、逆は必ずしも真ではありません。

`bitstring` は長さが8の倍数でない場合、JSONなどの外部形式に直接シリアライズできません。通常は整数など適切な型に変換する前の中間値として使います。

:::

<a id="bitsizebin-binary---integer"></a>

### bitsize(Bin: binary) -> integer

ビット列 `Bin` のビット数を返します。例：

```text
bitsize('abc') = 24
bitsize('你好') = 48
```

<a id="bytesziebin-binary---integer"></a>

### bytesize(Bin: binary) -> integer

バイト列 `Bin` のバイト数を返します。例：

```text
bytesize('abc') = 3
bytesize('你好') = 6
```

<a id="subbitsbin-binary-bitnum-integer---integer"></a>

### subbits(Bin: binary, BitNum: integer) -> integer

バイト列 `Bin` の先頭から長さ `BitNum` のビットを取得し、ビッグエンディアンの符号なし整数に変換します。これは `subbits(Bytes, 1, BitNum, 'integer', 'unsigned', 'big')` と同等です。

例：

```text
# 159 = 0x9F
subbits(hexstr2bin('9F4E58'), 8) = 159

# 40782 = 0x9F4E
subbits(hexstr2bin('9F4E58'), 16) = 40782

# bin2hexstr(base64_decode('n05Y')) = '9F4E58'
subbits(base64_decode('n05Y'), 8) = 159
```

<a id="subbitsbin-binary-start-integer-bitnum-integer---integer"></a>

### subbits(Bin: binary, Start: integer, BitNum: integer) -> integer

バイト列 `Bin` の位置 `Start`（1始まり）から長さ `BitNum` のビットを取得し、ビッグエンディアンの符号なし整数に変換します。これは `subbits(Bytes, Start, BitNum, 'integer', 'unsigned', 'big')` と同等です。

例：

```text
# 159 = 0x9F
subbits(hexstr2bin('9F4E58'), 1, 8) = 159

# 78 = 0x4E
subbits(hexstr2bin('9F4E58'), 9, 8) = 78

# bin2hexstr(base64_decode('n05Y')) = '9F4E58'
subbits(base64_decode('n05Y'), 9, 4) = 4
```

<a id="subbitsbin-binary-start-integer-bitnum-integer-outputtype-string-signedness-string-endianness-string---bitstring-integer-float"></a>

### subbits(Bin: binary, Start: integer, BitNum: integer, OutputType: string, Signedness: string, Endianness: string) -> bitstring | integer | float

バイト列 `Bin` の位置 `Start`（1始まり）から長さ `BitNum` のビットを取得し、指定されたバイト順 `Endianness` と符号属性 `Signedness` に従い、指定型 `OutputType` に変換します。

`OutputType` の値：

- bits：bitstringの略称
- integer
- float

`Signedness` の値：

- signed
- unsigned

`Endianness` の値：

- big
- little

`OutputType` が `float` の場合、`Signedness` は無効です。`OutputType` が `bits` の場合、`Signedness` と `Endianness` は無効です。

例：

```text
# 40782 = 0x9F4E
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'unsigned', 'big') = 40782
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'signed', 'big') = -24754

# 20127 = 0x4E9F
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'unsigned', 'little') = 20127

subbits(hexstr2bin('9F4E58'), 1, 16, 'float', 'unsigned', 'big') = -0.00713348388671875
subbits(hexstr2bin('9F4E58'), 1, 16, 'float', 'signed', 'big') = -0.00713348388671875
```

## エンコード・デコード関数

<a id="base64_decodedata-string---bytes-string"></a>

### base64_decode(Data: string) -> bytes | string

`Data` をBase64形式からデコードします。例：

```text
base64_decode('aGVsbG8=') = 'hello'
bin2hexstr(base64_decode('y0jN')) = 'CB48CD'
```

<a id="base64_decodedata-string-option1-string---bytes-string"></a>

### base64_decode(Data: string, Option1: string, ...) -> bytes | string

::: tip 注意

このオプション付き関数はEMQX 6.0.2以降で利用可能です。

:::

オプション付きでBase64形式からデコードします。

**オプション：**

- `no_padding`：パディング文字（`=`）なしでデコード。パディング省略のBase64文字列に有効。
- `urlsafe`：URLセーフBase64形式（`+` と `/` の代わりに `-` と `_`）でデコード。

これらのオプションは単独または組み合わせて使用可能で、順序は結果に影響しません。

**例：**

```sql
-- URLセーフBase64をデコード
SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"

-- パディングなしURLセーフBase64をデコード
SELECT base64_decode(payload, 'urlsafe', 'no_padding') as decoded FROM "t/#"
```

<a id="base64_encodedata-binary-string---string"></a>

### base64_encode(Data: binary | string) -> string

`Data` をBase64形式にエンコードします。例：

```text
base64_encode('hello') = 'aGVsbG8='
base64_encode(hexstr2bin('CB48CD')) = 'y0jN'
```

<a id="base64_encodedata-binary-string-option1-string---string"></a>

### base64_encode(Data: binary | string, Option1: string, ...) -> string

::: tip 注意

このオプション付き関数はEMQX 6.0.2以降で利用可能です。

:::

オプション付きでBase64形式にエンコードします。

**オプション：**

- `no_padding`：パディング文字（`=`）なしでエンコード。パディングを除去したい場合に有効。
- `urlsafe`：URLセーフBase64形式でエンコード。`+` と `/` の代わりに `-` と `_` を使い、URLに埋め込みやすくします。

これらのオプションは単独または組み合わせて使用可能で、順序は結果に影響しません。

**例：**

```sql
-- パディングなしでエンコード
SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"

-- URLセーフ文字でエンコード
SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"

-- 両方のオプションでエンコード（パディングなしかつURLセーフ）
SELECT base64_encode(payload, 'no_padding', 'urlsafe') as encoded FROM "t/#"
```

<a id="json_decodedata-string---array-map"></a>

### json_decode(Data: string) -> array | map

`Data` をJSON形式からデコードします。例：

```text
map_get('a', json_decode('{"a": 1}')) = 1
```

<a id="json_encodedata-array-map---string"></a>

### json_encode(Data: array | map) -> string

`Data` をJSON形式にエンコードします。例：

```text
json_encode([1,2,3]) = '[1,2,3]'
```

<a id="bin2hexstrdata-binary---string"></a>

### bin2hexstr(Data: binary) -> string

バイナリデータを対応する16進数文字列に変換します。例：

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="hexstr2bindata-string---binary"></a>

### hexstr2bin(Data: string) -> binary

16進数文字列を対応するバイナリデータに変換します。例：

```text
unzip(hexstr2bin('CB48CDC9C90700')) = 'hello'
```

<a id="sqlserver_bin2hexstrdata-binary-string---string"></a>

### sqlserver_bin2hexstr(Data: binary | string) -> string

任意のバイナリデータをMicrosoft SQL Serverのバイナリ型に変換します。つまり、`0x` プレフィックス付きのHEXエンコード文字列になります。

::: tip 注意

この関数はMicrosoft SQL Serverの `CONVERT` 関数と組み合わせて使用し、UTF-8エンコード非対応のSQL ServerバージョンにUTF-16リトルエンディアンエンコードされたUnicode文字列を書き込む際に利用できます。

:::

```
sqlserver_bin2hexstr('hello') = '0x68656C6C6F'
sqlserver_bin2hexstr(str_utf16_le('hello')) = '0x680065006C006C006F00'
sqlserver_bin2hexstr(str_utf16_le('你好')) = '0x604F7D59'
```

### スキーマレジストリ関数

`schema_encode` はマップを [Protobuf (Protocol Buffers)](https://developers.google.com/protocol-buffers) または [Avro](https://avro.apache.org/) のバイナリデータにエンコードします。`schema_decode` はそのバイナリデータをマップにデコードします。両関数は [スキーマレジストリ](schema-registry.md) に登録されたスキーマを使用します。

<a id="schema_encodeschemaid-string-data-map---binary"></a>

### schema_encode(SchemaID: string, Data: map) -> binary

指定したAvroスキーマで `Data` をエンコードします。スキーマレジストリでスキーマを作成しIDを取得してください。

<a id="schema_encodeschemaid-string-data-map-msgtype-string---binary"></a>

### schema_encode(SchemaID: string, Data: map, MsgType: string) -> binary

指定したProtobufスキーマで `Data` をエンコードします。スキーマレジストリでスキーマを作成しIDを取得してください。`MsgType` はProtobufスキーマ内の `Data` に対応するメッセージタイプを指定します。

<a id="schema_decodeschemaid-string-bin-binary---map"></a>

### schema_decode(SchemaID: string, Bin: binary) -> map

指定したAvroスキーマで `Bin` をデコードします。スキーマレジストリでスキーマを作成しIDを取得してください。

<a id="schema_decodeschemaid-string-bin-binary-msgtype-string---map"></a>

### schema_decode(SchemaID: string, Bin: binary, MsgType: string) -> map

指定したProtobufスキーマで `Bin` をデコードします。スキーマレジストリでスキーマを作成しIDを取得してください。`MsgType` はProtobufスキーマ内の `Data` に対応するメッセージタイプを指定します。

### **Sparkplug B関数**

EMQXはSparkplug Bメッセージのデコード・エンコード用の特殊関数（`spb_decode` と `spb_encode`）も備えています。詳細は [Sparkplug B](sparkplug.md) を参照してください。

## 日時変換関数

<a id="date_to_unix_tsunit-string-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, FormatString: string, DateTimeString: string) -> integer

日時文字列 `DateTimeString` をフォーマット文字列 `FormatString` に従って解析し、指定された時間単位 `Unit` のUnix時間に変換します。

利用可能な `Unit` は `second`, `millisecond`, `microsecond`, `nanosecond` です。

`FormatString` で使えるプレースホルダー：

| プレースホルダー | 意味 | 値の範囲 |
| ----------- | ------- | ------------|
| `%Y` | 4桁の年 | 0000 - 9999 |
| `%m` | 2桁の月 | 01 - 12 |
| `%d` | 2桁の日 | 01 - 31 |
| `%H` | 24時間表記の2桁の時 | 00 - 24 |
| `%M` | 2桁の分 | 00 - 59 |
| `%S` | 2桁の秒 | 00 - 59 |
| `%N` | ナノ秒 | 000000000 - 999999999 |
| `%6N` | マイクロ秒（ナノ秒の最初の6桁） | 000000 - 999999 |
| `%3N` | ミリ秒（ナノ秒の最初の3桁） | 000 - 999 |
| `%z` | タイムゾーンオフセット（±hhmm） | -1159 - +1159 |
| `%:z` | タイムゾーンオフセット（±hh:mm） | -11:59 - +11:59 |
| `%::z` | タイムゾーンオフセット（±hh:mm:ss） | -11:59:59 - +11:59:59 |

例：

```text
date_to_unix_ts('second', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00+08:00') = 1708671600
```

<a id="date_to_unix_tsunit-string-offset-string-integer-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, Offset: string | integer, FormatString: string, DateTimeString: string) -> integer

`DateTimeString` にタイムゾーンオフセットが含まれない場合、`Offset` で手動指定できます。その他の動作は `date_to_unix_ts/3` と同じです。`Offset` は文字列または秒数の整数で指定可能です。

文字列の場合、以下の形式が使えます：

- `Z` または `z`：UTCオフセット00:00
- `±hh[:mm][:ss]` または `±hh[mm][ss]`：UTCからの正負の時間オフセット
- `local`：システムのローカルタイムゾーンに対応するオフセット

例：

```text
date_to_unix_ts('second', '+08:00', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708671600
date_to_unix_ts('second', 'Z', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 07:00:00') = 1708671600
date_to_unix_ts('second', 14400, '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708686000
```

<a id="format_dateunit-string-offset-string-integer-formatstring-string-time-integer---string"></a>

### format_date(Unit: string, Offset: string | integer, FormatString: string, Time: Integer) -> string

Unix時間 `Time` を指定フォーマットの日時文字列に変換します。`Unit` はUnix時間の単位、`Offset` は出力日時のタイムゾーンオフセット、`FormatString` は出力日時のフォーマットを表します。

`date_to_unix_ts/3, 4` の `Unit`, `Offset`, `FormatString` と同じ値が使えます。

例：

```text
format_date('millisecond', '+08:00', '%Y-%m-%d %H:%M:%S.%6N%z', 1708933353472) = '2024-02-26 15:42:33.472000+0800'
format_date('millisecond', '+08:00', '%Y-%m-%d %H:%M:%S.%6N%:z', 1708933353472) = '2024-02-26 15:42:33.472000+08:00'
format_date('millisecond', '+08:20:30', '%Y-%m-%d %H:%M:%S.%3N%::z', 1708933353472) = '2024-02-26 16:03:03.472+08:20:30'
format_date('millisecond', 'Z', '%Y-%m-%d %H:%M:%S.%3N%:z', 1708933353472) = '2024-02-26 07:42:33.472+00:00'
format_date('millisecond', 28800, '%Y-%m-%d %H:%M:%S.%3N%:z', 1708933353472) = '2024-02-26 15:42:33.472+08:00'
```

### now_rfc3339() -> string

現在のシステム時刻を秒単位のRFC3339日時文字列で返します。例：

```text
now_rfc3339() = '2024-02-23T10:26:20+08:00'
```

<a id="now_rfc3339unit-string---string"></a>

### now_rfc3339(Unit: string) -> string

`now_rfc3339/0` と同様ですが、`Unit` で時間単位を指定できます。`second`, `millisecond`, `microsecond`, `nanosecond` をサポート。例：

```text
now_rfc3339('microsecond') = '2024-02-23T10:26:38.009706+08:00'
```

### now_timestamp() -> integer

現在のシステム時刻を秒単位のUnixタイムスタンプで返します。例：

```text
now_timestamp() = 1708913853
```

<a id="now_timestampunit-string---integer"></a>

### now_timestamp(Unit: string) -> integer

`now_timestamp/0` と同様ですが、`Unit` で時間単位を指定できます。`second`, `millisecond`, `microsecond`, `nanosecond` をサポート。例：

```text
now_timestamp('microsecond') = 1708913828814315
```

<a id="rfc3339_to_unix_tsdatetimestring-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string) -> integer

RFC3339準拠の日時文字列をUnixタイムスタンプに変換します。例：

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30Z') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30+08:00') = 1708674990
```

<a id="rfc3339_to_unix_tsdatetimestring-string-unit-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string, Unit: string) -> integer

`rfc3339_to_unix_ts/1` と同様ですが、`Unit` で返すUnixタイムスタンプの単位を指定できます。`second`, `millisecond`, `microsecond`, `nanosecond` をサポート。例：

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'second') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'millisecond') = 1708703790870
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'microsecond') = 1708703790870000
rfc3339_to_unix_ts('2024-02-23T15:56:30.535904509Z', 'nanosecond') = 1708703790535904509
```

<a id="timezone_to_offset_secondsoffset-string---integer"></a>

### timezone_to_offset_seconds(Offset: string) -> integer

タイムゾーンオフセット文字列を秒数の整数に変換します。以下の形式をサポート：

- `Z` または `z`：UTCオフセット00:00
- `±hh[:mm][:ss]` または `±hh[mm][ss]`：UTCからの正負の時間オフセット
- `local`：システムのローカルタイムゾーンに対応するオフセット

例：

```text
timezone_to_offset_seconds('Z') = 0
timezone_to_offset_seconds('+08:00') = 28800
timezone_to_offset_seconds('local') = 28800
```

<a id="unix_ts_to_rfc3339time-integer---string"></a>

### unix_ts_to_rfc3339(Time: integer) -> string

秒単位のUnixタイムスタンプをシステムのローカルタイムゾーンでRFC3339準拠の日時文字列に変換します。例：

```text
unix_ts_to_rfc3339(1708671600) = '2024-02-23T15:00:00+08:00'
```

<a id="unix_ts_to_rfc3339time-integer-unit-string---string"></a>

### unix_ts_to_rfc3339(Time: integer, Unit: string) -> string

`unix_ts_to_rfc3339/1` と同様ですが、`Unit` で時間単位を指定できます。`second`, `millisecond`, `microsecond`, `nanosecond` をサポート。例：

```text
unix_ts_to_rfc3339(1708671600766, 'millisecond') = '2024-02-23T15:00:00.766+08:00'
```

### MongoDB日時関数

<a id="mongo_date---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date() -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

現在時刻をMongoDBのISODate型または文字列で返します。MongoDB関連アクションやSQLテストでのみサポートされます。SQLテストでは文字列を返し、例：`ISODate("2024-02-23T15:00:00.123Z")`。文字列以外の戻り値は他の関数の入力として現在サポートされていません。

例：

```text
mongo_date() = 'ISODate("2024-02-23T15:00:00.123Z")'
```

<a id="mongo_datetimestamp-integer---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

指定したミリ秒単位のUnixタイムスタンプをMongoDBのISODate型または文字列に変換します。その他の動作は `mongo_date/0` と同じです。

例：

```text
mongo_date(now_timestamp('millisecond')) = 'ISODate(2024-02-23T15:48:57.871Z)'
```

<a id="mongo_datetimestamp-integer-unit-string---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer, Unit: string) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

指定したUnixタイムスタンプをMongoDBのISODate型または文字列に変換します。入力タイムスタンプの単位は `Unit` で指定可能です。その他の動作は `mongo_date/0` と同じです。

可能な `Unit` の値：

- `second`
- `millisecond`
- `microsecond`
- `nanosecond`

例：

```text
mongo_date(now_timestamp('microsecond'), 'microsecond') = 'ISODate(2024-02-23T15:51:01.232Z)'
```

## UUID関数

### uuid_v4() -> string

バージョン4のUUIDを生成します。例：

```text
uuid_v4() = 'f5bb7bea-a371-4df7-aa30-479add04632b'
```

### uuid_v4_no_hyphen() -> string

ハイフンなしのバージョン4UUIDを生成します。例：

```text
uuid_v4_no_hyphen() = 'f5bb7beaa3714df7aa3047921d017c59'
```

## システム関数

<a id="getenvname"></a>

### Getenv(Name)

環境変数 `Name` の値を返します。以下の制約があります：

- OS環境変数を読み取る際にプレフィックス `EMQXVAR_` が付加されます。例えば、`getenv('FOO_BAR')` は `EMQXVAR_FOO_BAR` を読み取ります。
- OS環境から読み込んだ値は不変です。

## 条件関数

<a id="coalescevalue1-any-value2-any---any"></a>

### coalesce(Value1: any, Value2: any) -> any

`Value1` がnullでなければ `Value1` を返し、そうでなければ `Value2` を返します。複数の値を判定したい場合は配列を渡す `coalesce(Values: array) -> any` を使います。配列内の最初の非null要素を返し、配列が空またはすべてnullならnullを返します。例：`coalesce([payload.value, payload.fallback, 0])`。

これはデータフィールドがnullかどうかを判定し、デフォルト値に置き換えたい場合に便利です。

例えば、`coalesce(payload.value, 0)` は `payload.value` がnullでなければそれを返し、nullなら `0` を返します。SQL式の `CASE WHEN is_null(payload.value) THEN 0 ELSE payload.value END` と同等ですが簡潔です。

::: tip 注意

EMQXルールSQLではnull値の文字列表現はデフォルトで `'undefined'` です。

:::

<a id="coalesce_nevalue1-any-value2-any---any"></a>

### coalesce_ne(Value1: any, Value2: any) -> any

`coalesce` と似ていますが、`Value1` がnullまたは空文字列の場合に `Value2` を返します。

::: tip 注意

EMQXルールSQLではnull値の文字列表現はデフォルトで `'undefined'` です。

:::
