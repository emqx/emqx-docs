---
description: "EMQXルールSQLの関数シグネチャ、制約、バージョンごとの対応範囲、および変換例を参照できます。"
---

<a id="built-in-sql-functions"></a>

# 組み込みSQL関数

ルールSQL式でこれらの関数を使用して、選択したフィールドを変換したり、メッセージをフィルタリングしたりできます。シグネチャ、制約、対応バージョン、および例を用途別にまとめています。

- [数学関数](#mathematical-functions)
- [データ型判定関数](#data-type-judgment-functions)
- [データ型変換関数](#data-type-conversion-functions)
- [文字列操作関数](#string-operation-functions)
- [マップ操作関数](#map-operation-functions)
- [配列操作関数](#array-operation-functions)
- [ハッシュ関数](#hashing-functions)
- [圧縮・解凍関数](#compression-and-decompression-functions)
- [ビット演算関数](#bit-operation-functions)
- [ビット列操作関数](#bit-sequence-operation-functions)
- [エンコード・デコード関数](#encoding-and-decoding-functions)
- [日時変換関数](#date-and-time-conversion-functions)
- [UUID関数](#uuid-functions)
- [システム関数](#system-function)
- [条件関数](#conditional-functions)

ルールSQLから独自の関数を呼び出すには、[ルールSQLユーザー定義関数（UDF）プラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-rule-udf.md)を使用してください。

関数のシグネチャは `name(argument: type) -> return type` の形式で表記します。縦棒は、複数の型が受け入れられることを意味します。

```text
FuncName(Arg 1: Type 1 | ..., ...) -> Type 1 | ...
```

例えば、`acos(X: integer | float) -> float` は、引数 `X` のデータ型が整数または浮動小数点数であり、戻り値のデータ型は浮動小数点数であることを意味します。

引数が規定の範囲を超えたり、サポートされていないデータ型を使用した場合、現在のSQL実行は失敗し、失敗回数が1増加しますのでご注意ください。

::: tip 注意

1. 一部のエスケープシーケンスは使用時にアンエスケープが必要です。詳細は [unescape関数](#unescapestring-string---string) を参照してください。
2. EMQX 5.0以降、複雑なデータ変換に [jq構文](https://jqlang.org/manual/) を使用可能です。詳細は [jq関数](rule-sql-jq.md) セクションをご覧ください。

:::

<a id="mathematical-functions"></a>

## 数学関数

EMQXは幅広い数学関数をサポートしています：

- 三角関数および双曲線関数：sin、cos、tan、asin、acos、atan、sinh、cosh、tanh、asinh、acosh、atanh
- 数値関数：abs、ceil、floor、round、sqrt、fmod
- 指数関数・対数関数：exp、power、log、log10、log2

<a id="absx-integer---integer"></a>

### abs(X: integer) -> integer

整数 `X` の絶対値を返します。例：

```text
abs(-12) = 12
```

::: tip 注意

この関数は整数を受け取ります。浮動小数点数を引数として渡すと、SQL関数の引数エラーが発生します。

:::

<a id="acosx-integer-float---float"></a>

### acos(X: integer | float) -> float

`X` のアークコサイン（ラジアン単位）を返します。`X` の範囲は `[-1, 1]` です。例：

```text
acos(0.5) = 1.0471975511965976
```

<a id="acoshx-integer-float---float"></a>

### acosh(X: integer | float) -> float

`X` の双曲線アークコサイン（ラジアン単位）を返します。`X` は1以上でなければなりません。例：

```text
acosh(1.5) = 0.9624236501192069
```

<a id="asinx-integer-float---float"></a>

### asin(X: integer | float) -> float

`X` のアークサイン（ラジアン単位）を返します。`X` の範囲は `[-1, 1]` です。例：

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

`X` のアークタンジェント（ラジアン単位）を返します。例：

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

角度 `X`（ラジアン単位）のコサインを返します。例：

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

自然対数の底の `X` 乗（`e^X`）を返します。例：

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

`X` の自然対数を返します。`X` は0より大きくなければなりません。例：

```text
log(7.38905609893065) = 2.0
```

<a id="log10x-integer-float---float"></a>

### log10(X: integer | float) -> float

`X` の底10の対数を返します。`X` は0より大きくなければなりません。例：

```text
log10(100) = 2.0
```

<a id="log2x-integer-float---float"></a>

### log2(X: integer | float) -> float

`X` の底2の対数を返します。`X` は0より大きくなければなりません。例：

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

角度 `X`（ラジアン単位）のサインを返します。例：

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

角度 `X`（ラジアン単位）のタンジェントを返します。例：

```text
tan(0.5) = 0.5463024898437905
```

<a id="tanhx-integer-float---float"></a>

### tanh(X: integer | float) -> float

`X` の双曲線タンジェントを返します。例：

```text
tanh(0.5) = 0.46211715726000974
```

<a id="data-type-judgment-functions"></a>

## データ型判定関数

指定したフィールドのデータ型を判定し、指定したデータ型に合致するかどうかを真偽値で返します。

<a id="is_arrayterm-any---boolean"></a>

### is_array(Term: any) -> boolean

> 'any' はすべてのデータ型を表します。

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

`Term` がブール型か判定します。例：

```text
is_bool(true) = true
is_bool(false) = false
is_bool('true') = false
```

<a id="is_floatterm-any---boolean"></a>

### is_float(Term: any) -> boolean

`Term` が浮動小数点数型か判定します。例：

```text
is_float(123.4) = true
is_float(123) = false
```

<a id="is_intterm-any---boolean"></a>

### is_int(Term: any) -> boolean

`Term` が整数型か判定します。例：

```text
is_int(123) = true
is_int(123.4) = false
```

<a id="is_mapterm-any---boolean"></a>

### is_map(Term: any) -> boolean

`Term` がマップ型か判定します。例：

```text
is_map(json_decode('{"value": 1}')) = true
is_map(json_decode('[{"value": 1}]')) = false
```

<a id="is_nullterm-any---boolean"></a>

### is_null(Term: any) -> boolean

変数 `Term` が未定義か判定します。この関数は変数に値が割り当てられているかを判定しますが、値がJSONの `null` であっても未定義とはみなしません。

例：

```sql
is_null(this_is_an_unassigned_variable) = true
is_null(map_get('b', json_decode('{"a": 1}'))) = true
is_null(map_get('b', json_decode('{"b": null}'))) = false
```

<a id="is_null_varterm-any---boolean"></a>

### is_null_var(Term: any) -> boolean

変数 `Term` が未定義または `null` か判定します。例：

```sql
is_null_var(this_is_an_unassigned_variable) = true
is_null_var(map_get('b', json_decode('{"a": 1}'))) = true
is_null_var(map_get('b', json_decode('{"b": null}'))) = true
```

<a id="is_not_null_varterm-any---boolean"></a>

### is_not_null_var(Term: any) -> boolean

`is_null_var` の逆で、変数 `Term` が定義されており、かつ `null` でないか判定します。

<a id="is_numterm-any---boolean"></a>

### is_num(Term: any) -> boolean

`Term` が整数型または浮動小数点数型か判定します。例：

```text
is_num(123) = true
is_num(123.4) = true
is_num('123') = false
```

<a id="is_strterm-any---boolean"></a>

### is_str(Term: any) -> boolean

`Term` が文字列型か判定します。例：

```text
is_str('123') = true
is_str(123) = false
```

<a id="is_emptyarray-or-map---boolean"></a>

### is_empty(Array or Map) -> boolean

配列 `Array` またはマップ `Map` が空か判定します。例：

```text
is_empty(json_decode('{}')) = true
is_empty('{}') = true
is_empty('{"key" : 1}') = false
is_empty(map_get('key', '{"key" : []}')) = true
is_empty(map_get('key', '{"key" : [1]}')) = false
```

<a id="data-type-conversion-functions"></a>

## データ型変換関数

<a id="boolterm-boolean-integer-string---boolean"></a>

### bool(Term: boolean | integer | string) -> boolean

`Term` をブール値に変換します。`Term` に指定できるのはブール型、0または1の整数型、trueまたはfalseの文字列型のみです。

例：

```text
# Correct
bool(true) = true
bool(0) = false
bool('false') = false

# Wrong
bool(20)
bool('True')
```

<a id="floatterm-float-integer-string---float"></a>

### float(Term: float | integer | string) -> float

`Term` を浮動小数点数に変換します。

`Term` が文字列の場合、指数表記も使用可能です（例：`float('3.14e4')`）。浮動小数点数は最大16桁の有効数字をサポートします。文字列で表現された浮動小数点数の有効数字が16桁を超える場合、変換時に丸め誤差が発生する可能性があります。

例：

```text
float(20) = 20.0

float('3.14') = 3.14
float('3.14e4') = 31400
float('3.14e+4') = 31400
float('3.14e-4') = 0.000314
float('3.14E-4') = 0.000314

# Once the significant digits exceed 16, due to rounding errors, disparate inputs may yield identical outputs.
float('0.12345678901234566') = 0.12345678901234566
float('0.12345678901234567') = 0.12345678901234566
```

<a id="floatterm-float-integer-string-decimals-integer---float"></a>

### float(Term: float | integer | string, Decimals: integer) -> float

`Term` を小数点以下最大 `Decimals` 桁の浮動小数点数に変換します。`Decimals` の範囲は `(0, 253]` です。それ以外の動作は `float/1` と同じです。例：

```text
float('3.1415926', 3) = 3.142
float('0.000012345', 5) = 0.00001
```

<a id="float2strfloat-float-decimals-integer---string"></a>

### float2str(Float: float, Decimals: integer) -> string

浮動小数点数 `Float` を文字列に変換します。小数点以下最大 `Decimals` 桁まで含み、末尾のゼロは切り捨てられます。`Decimals` の範囲は `[0, 253]` です。`Float` の有効数字が16桁を超える場合、変換時に丸め誤差が発生する可能性があります。

浮動小数点数はコンピュータ上で正確に格納できないため、`Decimals` が `Float` の小数点以下の桁数（先行ゼロ含む）より大きい場合、`float2str` は `Float` の2進近似値の10進表現を返すことがあります。

例：

```text
float2str(0.1, 5) = '0.1'
float2str(0.1, 20) = '0.10000000000000000555'
float2str(0.1, 25) = '0.1000000000000000055511151'
float2str(0.00000000001, 20) = '0.00000000001'

# trailing zeros will be truncated
float2str(0.100001, 5) = '0.1'

# Once the significant digits exceed 16, due to rounding errors, disparate inputs may yield identical outputs.
float2str(123456789.01234565, 8) = '123456789.01234566'
float2str(123456789.01234566, 8) = '123456789.01234566'
```

<a id="intterm-boolean-float-integer-string---integer"></a>

### int(Term: boolean | float | integer | string) -> integer

`Term` を整数に変換します。

`Term` がブール値の場合、trueは数値1に、falseは数値0に変換されます。

`Term` が浮動小数点数の場合、`Term` を切り下げて、その値以下の最大の整数に変換します。

`Term` が文字列の場合、少なくとも1つの数字が必要です。先頭に1文字の `+` または `-` を付けることもできます。先頭のゼロは無視されます。数学的な数値表記にも対応しています。

`Term` が整数の場合、`Term` をそのまま返します。

例：

```text
# Correct
int(true) = 1
int(3.14) = 3
int(-3.14) = -4
int('-100') = -100
int('+200') = 200
int('0010') = 10
int('3.1415e2') = 314
int(substr('Number 100', 7)) = 100

# Wrong
int('-100+200')
int('Number 100')
```

<a id="strterm-any---string"></a>

### str(Term: any) -> string

任意の型の `Term` を文字列に変換します。

`Term` がマップまたは配列の場合、`str` 関数は `Term` をJSONとしてエンコードします。

`Term` が浮動小数点数の場合、`str` 関数は対応する文字列を返し、小数部の末尾のゼロを除去します。返される文字列は小数点以下最大10桁です。さらに桁数が必要な場合は `float2str` 関数を使用してください。

例：

```text
str(100) = '100'
str(nth(1, json_decode('[false]'))) = 'false'
str(json_decode('{"msg": "hello"}')) = '{"msg":"hello"}'
str(json_decode('[{"msg": "hello"}]')) = '[{"msg":"hello"}]'

# Trailing zeros are truncated
# Up to 10 digits are preserved past the decimal point
str(0.30000000040) = '0.3000000004'
str(0.30000000004) = '0.3'

# Rounded to 10 digits after the decimal
# Rounded after the 10th digit
str(3.14159265359) = '3.1415926536'
str(0.000000314159265359) = '0.0000003142'
```

<a id="str_utf8term-any---string"></a>

### str_utf8(Term: any) -> string

任意の `Term` をUTF-8エンコードされた文字列に変換します。

動作は `str(Any)` と同じです。

```text
str_utf8(100) = '100'
str_utf8(nth(1, json_decode('[false]'))) = 'false'
str_utf8(json_decode('{"msg": "hello"}')) = '{"msg":"hello"}'
str_utf8(json_decode('[{"msg": "hello"}]')) = '[{"msg":"hello"}]'

# Trailing zeros are truncated
# Up to 10 digits are preserved past the decimal point
str_utf8(0.30000000040) = '0.3000000004'
str_utf8(0.30000000004) = '0.3'

# Rounded to 10 digits after the decimal
# Rounded after the 10th digit
str_utf8(3.14159265359) = '3.1415926536'
str_utf8(0.000000314159265359) = '0.0000003142'
```

<a id="str_utf16_leterm-any---binary"></a>

### str_utf16_le(Term: any) -> binary

任意の `Term` をUTF-16リトルエンディアンでエンコードされたバイナリ文字列に変換します。

::: tip 注意

UTF-16リトルエンディアンでエンコードされた文字列は、JSONオブジェクト内では正しく表示されない場合があります。通常、EMQXではバイナリデータとして扱われます。読み取り可能な16進数の文字列に変換するには、`bin2hexstr` 関数を使用してください。
このエンコード方式は一般に、リトルエンディアンのUTF-16エンコードを使用するMicrosoft SQL Serverなどのシステムで使用されます。

:::

```text
# Unicode `h`:
# |                          h(\u68)                              |
# | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 1 | 1 | 0 | 1 | 0 | 0 | 0 | (big endian)
# |              0x00             |              0x68             |
# | 0 | 1 | 1 | 0 | 1 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | (little endian)
# |              0x68             |              0x00             |
str_utf16_le('h') = 'h\u0000'

bin2hexstr(str_utf16_le('hello')) = '680065006C006C006F00'
```

<a id="string-operation-functions"></a>

## 文字列操作関数

文字列の大文字・小文字変換、空白除去、部分文字列抽出、置換、エスケープ・アンエスケープなどに使用します。

<a id="asciichar-string---integer"></a>

### ascii(Char: string) -> integer

文字 `Char` のASCIIコードを返します。`Char` に複数文字含まれる場合は最初の文字のコードのみ返します。例：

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

`String` 内で部分文字列 `SearchPattern` を検索し、`SearchPattern` より前の文字列を削除して残りを返します。`SearchPattern` が見つからない場合は空文字列を返します。`find(String, SearchPattern, 'leading')` と同じ動作です。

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

配列 `Array` の要素を区切り文字 `Sep` で連結して1つの文字列にします。例：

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

`trim/1` と同様ですが、先頭の空白文字のみ削除します。例：

```text
ltrim('\t  hello  \n') = 'hello  \n'
ltrim('\t  hello \r\n') = 'hello  \r\n'
```

<a id="padstring-string-length-integer---string"></a>

### pad(String: string, Length: integer) -> string

`String` の末尾にスペースを追加して指定長さにします。例：

```text
pad('hello', 8) = 'hello   '
```

<a id="padstring-string-length-integer-direction-string---string"></a>

### pad(String: string, Length: integer, Direction: string) -> string

`pad/2` と同様ですが、`Direction` でパディング方向を指定できます。`leading` は先頭にスペース、`trailing` は末尾にスペース、`both` は両端にスペースを追加します。

`both` 指定時、追加するスペース数が奇数の場合は末尾に多く追加されます。

例：

```text
pad('hello', 8, 'leading') = '   hello'
pad('hello', 8, 'trailing') = 'hello   '
pad('hello', 8, 'both') = ' hello  '
```

<a id="padstring-string-length-integer-direction-string-char-string---string"></a>

### pad(String: string, Length: integer, Direction: string, Char: string) -> string

`pad/3` と同様ですが、指定したグラフェムクラスタ `Char` でパディングします。

ルールエンジンは `Char` の合法性をチェックしないため、`Char` が複数文字でも1文字として扱います。例：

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

正規表現 `Expression` にマッチした部分を文字列 `Replacement` で置換します。マッチがなければ元の文字列を返します。例：

```text
regex_replace('hello 123', '\d+', 'world') = 'hello world'
regex_replace('a;b; c', ';\s*', ',') = 'a,b,c'
```

<a id="regex_extractstring-string-expression-string---string"></a>

### regex_extract(String: string, Expression: string) -> [string]

::: tip 注意

この関数はEMQX v5.7.1で導入されました。

:::

この関数は、指定された文字列内でキャプチャグループを含む正規表現パターンを非グローバル検索します。
完全一致部分そのものを除いて、正規表現に基づき文字列の一部を抽出できます。

一致が見つかった場合は、一致したキャプチャグループをすべてリストで返します。一致が見つからない場合、またはキャプチャされたグループがない場合は、空のリストを返します。

Examples:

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

文字列 `String` の先頭にある `Prefix` を削除します。`String` が `Prefix` で始まらない場合は元の文字列を返します。例：

```text
rm_prefix('foo/bar', 'foo/') = 'bar'
rm_prefix('foo/bar', 'xxx/') = 'foo/bar'
```

<a id="rtrimstring-string---string"></a>

### rtrim(String: string) -> string

`trim/1` と同様ですが、末尾の空白文字のみ削除します。例：

```text
rtrim('\t  hello  \n') = '\t  hello'
rtrim('\t  hello \r\n') = '\t  hello'
```

<a id="splitstring-string-separator-string---array"></a>

### split(String: string, Separator: string) -> array

`String` を区切り文字 `Separator` で分割し、部分文字列の配列を返します。

隣接する複数の区切り文字は1つとして扱われず、空文字列が結果に含まれる場合があります。`split/2` はデフォルトで結果のトリムと空文字列の除去を行います。空文字列を残したい場合は `split(String, Separator, 'notrim')` を使用してください。

`Separator` は複数文字でも構い、まとめて1つの区切り文字として扱われます。複数の区切り文字を指定したい場合は `tokens` 関数を使用してください。

例：

```text
split('a;', ';') = ['a']
split('a;b;c', ';') = ['a', 'b', 'c']
split('a;;b;;c', ';') = ['a', 'b', 'c']

# Note the space before Howell Wise
split('Sienna Blake; Howell Wise', ';') = ['Sienna Blake', ' Howell Wise']
split('Sienna Blake; Howell Wise', '; ') = ['Sienna Blake', 'Howell Wise']
```

<a id="splitstring-string-separator-string-option-string---array"></a>

### split(String: string, Separator: string, Option: string) -> array

`split/2` と同様ですが、`Option` で処理する区切り文字の位置や空文字列の返却を指定できます。

`Option` の値：

- `notrim`：文字列内のすべての区切り文字を処理し、戻り値に空文字列が含まれることがあります。
- `leading`：先頭の区切り文字のみを処理し、戻り値に空文字列は含まれません。
- `leading_notrim`：先頭の区切り文字のみを処理し、戻り値に空文字列が含まれることがあります。
- `trailing`：末尾の区切り文字のみを処理し、戻り値に空文字列は含まれません。
- `trailing_notrim`：末尾の区切り文字のみを処理し、戻り値に空文字列が含まれることがあります。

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

`Format` に従って文字列をフォーマットして返します。`Format` 文字列は通常文字と制御シーケンスを含みます。

制御シーケンスの形式は一般に `~F.P.PadModC` です。

文字 `C` は使用する制御シーケンスの種類を指定します。必須フィールドはこれだけです。`F`、`P`、`Pad`、`Mod` はすべてオプションです。詳細は <https://www.erlang.org/doc/apps/stdlib/io.html#fwrite-1> を参照してください。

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

`String` の位置 `Start` から末尾までの部分文字列を返します。文字列の添字は0から始まります。例：

```text
substr('hello', 0) = 'hello'
substr('hello world', 6) = 'world'
```

<a id="substrstring-string-start-integer-length-integer---string"></a>

### substr(String: string, Start: integer, Length: integer) -> string

`String` の位置 `Start` から最大長 `Length` の部分文字列を返します。添字は0始まり。例：

```text
substr('hello world!', 6, 5) = 'world'
```

<a id="tokensstring-string-separatorlist-string---array"></a>

### tokens(String: string, SeparatorList: string) -> array

`String` を `SeparatorList` の文字で分割し、部分文字列のリストを返します。

隣接する複数の区切り文字は1つとして扱われ、空文字列は発生しません。

例：

```text
tokens('a,b;c,d', ',;') = ['a', 'b', 'c', 'd']
tokens('a;;b', ';') = ['a', 'b']
```

<a id="tokensstring-string-separatorliststring-nocrlf-string---array"></a>

### tokens(String: string, SeparatorList:string, NoCRLF: string) -> array

`tokens/2` と同様ですが、`NoCRLF` に `nocrlf` を指定すると改行コードも区切り文字として扱います。例：

```text
tokens('a\rb\nc\r\nd', ';', 'nocrlf') = ['a', 'b', 'c', 'd']
```

<a id="trimstring-string---string"></a>

### trim(String: string) -> string

`String` の先頭と末尾から空白文字（スペース、タブ、フォームフィード、改行など）を削除します。`\r\n` はUnicodeのグラフェムクラスタとして一括削除されます。例：

```text
trim('\t  hello  \n') = 'hello'
trim('\t  hello \r\n') = 'hello'
```

<a id="unescapestring-string---string"></a>

### unescape(String: string) -> string

エスケープシーケンスを元の文字に戻します。SQLでエスケープシーケンスを使用する場合は、正しく処理するためにこの関数でアンエスケープしてください。

::: tip 注意

EMQX v5.7.0以降で利用可能です。

:::

例えば、ペイロードが改行区切りの文字列の場合：

```text
32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3
87.2
12.3
my-device
```

`\n` で分割したい場合、以下のSQLは期待通り動作しません：

```sql
SELECT split(payload, '\n') as device_info FROM 't/#'
```

結果：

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

結果：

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

**`unescape` 関数がサポートするエスケープシーケンス：**

- 標準Cのエスケープシーケンス：

- `\n`：改行（LF）
  - `\t`：水平タブ（HT）
  - `\r`：復帰（CR）
  - `\b`：バックスペース（BS）
  - `\f`：フォームフィード（FF）
  - `\v`：垂直タブ（VT）
  - `\'`：シングルクォート（'）
  - `\"`：ダブルクォート（"）
  - `\\`：バックスラッシュ（\）
  - `\?`：クエスチョンマーク（?）
  - `\a`：アラート（ベル、BEL）

- 16進エスケープコード：

- `\xH...`：`H...` は1文字以上の16進数（0-9, A-F, a-f）で、任意のUTF-32文字をエンコード可能。

未認識のエスケープシーケンスや無効なUnicode文字の場合、例外が発生します。

<a id="upperstring-string---string"></a>

### upper(String: string) -> string

`String` の小文字を大文字に変換します。例：

```text
upper('hello') = 'HELLO'
```

<a id="map-operation-functions"></a>

## マップ操作関数

<a id="map_getkey-string-map-map---any"></a>

### map_get(Key: string, Map: map) -> any

`Map` の指定した `Key` の値を返します。存在しない場合は `undefined` を返します。例：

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

EMQX 6.1.5以降で利用可能です。EMQX Mapping Tablesプラグインがインストールかつ起動している必要があります。

:::

[EMQX Mapping Tablesプラグイン](../../guides/extensions/plugin-catalog/6.3/emqx-maptabs.md)で管理されるマッピングテーブルの行を検索します。テーブルやキーが存在しない、またはキーの型が合わない場合は `undefined` を返します。

キーの比較は型変換なしの厳密一致です。例えば整数キー `50` と文字列キー `'50'` は異なるキーです。

例：

```text
maptab_lookup('signals', 1) = json_decode('{"signal_name":"temperature_c","start_bit":17,"length":8,"type":"integer","signedness":"signed","endian":"big"}')
maptab_lookup('signals', 3) = undefined
```

<a id="maptab_lookuptable-string-key-string-integer-defaultrow-map---map"></a>

### maptab_lookup(Table: string, Key: string | integer, DefaultRow: map) -> map

`maptab_lookup/2` と同様ですが、検索失敗時に指定した `DefaultRow` を返します。`DefaultRow` は `map_new()`、`map_put(...)`、または `json_decode('{...}')` で作成します。

返された行を他の関数の入力に使う場合、その関数が必要とするすべてのフィールドを含めてください。空のデフォルト行（例：`map_new()`）はフィールドが `undefined` のままです。

例：

```text
maptab_lookup('signals', 3, json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')) = json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')
```

<a id="maptab_lookuptable-string-key-string-integer-field-string---any-undefined"></a>

### maptab_lookup(Table: string, Key: string | integer, Field: string) -> any | undefined

一致した行の指定フィールドを返します。テーブル、キー、フィールドが存在しない、またはキーの型が合わない場合は `undefined` を返します。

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

`FOREACH` 内で `maptab_lookup` を使う場合、欠損する可能性のある行のフィールドアクセスはガードしてください。例えば、`maptab_lookup('signals', item_id)` が `undefined` を返した場合、`sig.start_bit` を `subbits` に渡すとそのメッセージのSQL実行全体が失敗します。`CASE WHEN is_map(sig)` を使うか完全なデフォルト行を用意してください。

<a id="map_putkey-string-value-any-map-map---map"></a>

### map_put(Key: string, Value: any, Map: map) -> map

`Map` に `Key` と対応する `Value` を挿入し、更新後のマップを返します。`Key` が既に存在する場合は値を上書きします。例：

```text
map_get('b', map_put('b', 1, json_decode('{"a": 1}'))) = 1
map_get('a', map_put('a', 2, json_decode('{"a": 1}'))) = 2
```

<a id="map_to_redis_hset_argsmap---list"></a>

### map_to_redis_hset_args(Map) -> list

::: tip 注意

この関数はEMQX v5.7.1で導入されました。

:::

この関数は、マップをフィールド名と値のリストに変換します。Redisの `HSET`（または `HMSET`）コマンドの書式設定に使用します。

変換は `SELECT map_to_redis_hset_args(payload.value) as hset_fields FROM "t/1"` のようなルールで指定します。これにより、Redisアクションのコマンドテンプレート `HMSET name1 ${hset_fields}` で使用できる `hset_fields` 変数が準備されます。

例えば、`payload.value` がマップ `{"a" : 1, "b": 2}` の場合、生成されるコマンドは `HMSET name1 b 2 a 1` となることがあります。マップ内のフィールドの順序は不定であることに注意してください。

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

`Map` の指定した `Key` の値を返します。存在しない場合は `undefined` を返します。配列で複数キーを指定すると、ネストされたマップから対応する値を取得できます。例：

```text
mget('c', json_decode('{"a": {"b": 1}}')) = undefined
json_encode(mget('a', json_decode('{"a": {"b": 1}}'))) = '{"b": 1}'
mget(['a', 'b'], json_decode('{"a": {"b": 1}}')) = 1
```

<a id="mputkey-string-array-value-any-map-map---map"></a>

### mput(Key: string | array, Value: any, Map: map) -> map

`Map` に `Key` と対応する `Value` を挿入し、更新後のマップを返します。`Key` が既に存在する場合は値を上書きします。配列で複数キーを指定すると、ネストされたマップにデータを挿入できます。例：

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

<a id="array-operation-functions"></a>

## 配列操作関数

<a id="containsitem-any-array-array---boolean"></a>

### contains(Item: any, Array: array) -> boolean

配列 `Array` に指定した `Item` が含まれているか判定します。例：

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
# Correct
first(['John', 'David']) = 'John'

# Wrong
first([])
```

<a id="lastarray-array---any"></a>

### last(Array: array) -> any

配列 `Array` の最後の要素を返します。`Array` は空であってはなりません。例：

```text
# Correct
last(['John', 'David']) = 'David'

# Wrong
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

`Array` のN番目の要素を返します。`N` は `Array` の長さ以下にしてください。例：

```text
# Correct
nth(1, [1,2,3]) = 1

# Wrong
nth(0, [1,2,3])
nth(4, [1,2,3])
```

<a id="sublistlength-integer-array-array---any"></a>

### sublist(Length: integer, Array: array) -> any

配列 `Array` の先頭から最大長 `Length` の部分配列を返します。`Length` が `Array` の長さを超える場合は全体を返します。例：

```text
sublist(3, [1,2,3,4]) = [1,2,3]
sublist(10, [1,2,3,4]) = [1,2,3,4]
```

<a id="subliststart-integer-length-integer-arrayarray---any"></a>

### sublist(Start: integer, Length: integer, Array:array) -> any

`sublist/2` と同じですが、`Start` で戻り値の開始要素を指定できます。要求された範囲が `Array` の末尾を超える場合は、`Start` から末尾までの残りの要素が返されます。例：

```text
sublist(2, 10, [1,2,3,4]) = [2,3,4]
```

<a id="hashing-functions"></a>

## ハッシュ関数

<a id="md5string-string---string"></a>

### md5(String: string) -> string

任意長の文字列 `String` に対し、128ビットのMD5ハッシュ値を計算します。結果は32桁の16進数文字列で、小文字(a〜f)固定です。

例：

```text
md5('hello') = '5d41402abc4b2a76b9719d911017c592'
```

<a id="shastring-string---string"></a>

### sha(String: string) -> string

任意長の文字列 `String` に対し、160ビットのSHA-1ハッシュ値を計算します。結果は40桁の16進数文字列で、小文字(a〜f)固定です。

例：

```text
sha('hello') = 'aaf4c61ddcc5e8a2dabede0f3b482cd9aea9434d'
```

<a id="sha256string-string---string"></a>

### sha256(String: string) -> string

任意長の文字列 `String` に対し、256ビットのSHA-2ハッシュ値を計算します。結果は64桁の16進数文字列で、小文字(a〜f)固定です。

例：

```text
sha256('hello') = '2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824'
```

<a id="hash_to_rangevalue-string-min-integer-max-integer---integer"></a>

### hash_to_range(Value: string, Min: integer, Max: integer) -> integer

EMQX 6.2.3以降で利用可能。

SHA-256で `Value` をハッシュ化し、ハッシュ値を `[Min, Max]` の範囲の整数にマッピングします。`Min` は `Max` 以下でなければなりません。

メッセージフィールドから安定したバケットやシャード番号を取得する際に便利です。例えばトピックのセグメントでデバイスを複数のルールやアクションに分散する場合など。

例：

```text
hash_to_range('A_C001', 0, 3) = 0
hash_to_range(nth(2, tokens(topic, '/')), 0, 3)
```

<a id="map_to_rangevalue-integer-string-min-integer-max-integer---integer"></a>

### map_to_range(Value: integer | string, Min: integer, Max: integer) -> integer

EMQX 6.2.3以降で利用可能。

`Value` を `[Min, Max]` の範囲の整数にマッピングします。`Min` は `Max` 以下でなければなりません。

`Value` が整数の場合は直接マッピングし、非空文字列の場合はバイナリ表現を符号なし整数に変換してマッピングします。

例：

```text
map_to_range(7, 0, 3) = 3
map_to_range('a', 0, 3) = 1
```

<a id="compression-and-decompression-functions"></a>

## 圧縮・解凍関数

注：バイナリデータは直接JSONエンコードできないため、`bin2hexstr` 関数で16進文字列に変換してください。

<a id="gunzipdata-binary---binary-string"></a>

### gunzip(Data: binary) -> binary | string

`Data` を解凍します。`Data` はgzヘッダーと末尾のチェックサムを含む必要があります。例：

```text
gunzip(hexstr2bin('1F8B0800000000000013CB48CDC9C9070086A6103605000000')) = 'hello'
```

<a id="gzipdata-binary-string---binary"></a>

### gzip(Data: binary | string) -> binary

DEFLATEアルゴリズムで `Data` を圧縮し、gzヘッダーと末尾のチェックサムを含む圧縮結果を返します。例：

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

DEFLATEアルゴリズムで `Data` を圧縮し、zlibヘッダーとチェックサムを含まない圧縮結果を返します。例：

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="zip_compressdata-binary-string---binary"></a>

### zip_compress(Data: binary | string) -> binary

DEFLATEアルゴリズムで `Data` を圧縮し、zlibヘッダーと末尾のチェックサムを含む圧縮結果を返します。例：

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

EMQX 6.2.3以降で利用可能。

LZ4フレーム形式で `Data` を圧縮します。例：

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

<a id="lz4_uncompressdata-binary---binary-string"></a>

### lz4_uncompress(Data: binary) -> binary | string

EMQX 6.2.3以降で利用可能。

LZ4フレーム形式で圧縮された `Data` を解凍します。例：

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

<a id="bit-operation-functions"></a>

## ビット演算関数

<a id="bitandnum1-integer-num2-integer---integer"></a>

### bitand(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのANDを返します。入力と出力は符号付き整数です。例：

```text
bitand(10, 8) = 8
bitand(-10, -8) = -16
```

<a id="bitnotnum-integer---integer"></a>

### bitnot(Num: integer) -> integer

`Num` のビットごとの否定を返します。入力と出力は符号付き整数です。例：

```text
bitnot(10) = -11
bitnot(-12) = 11
```

<a id="bitslnum-integer-shift-integer---integer"></a>

### bitsl(Num: integer, Shift: integer) -> integer

`Num` を左に `Shift` ビットシフトし、右端を0で埋めます。例：

```text
bitsl(8, 2) = 32
bitsl(-8, 2) = -32
```

<a id="bitsrnum-integer-shift-integer---integer"></a>

### bitsr(Num: integer, Shift: integer) -> integer

`Num` を右に `Shift` ビットシフトし、左端を符号ビットで埋めます（正数は0、負数は1）。例：

```text
bitsr(8, 2) = 2
bitsr(8, 4) = 0
bitsr(-8, 2) = -2
bitsr(-8, 6) = -1
```

<a id="bitornum1-integer-num2-integer---integer"></a>

### bitor(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのORを返します。例：

```text
bitor(10, 8) = 10
bitor(-10, -8) = -2
```

<a id="bitxornum1-integer-num2-integer---integer"></a>

### bitxor(Num1: integer, Num2: integer) -> integer

`Num1` と `Num2` のビットごとのXORを返します。例：

```text
bitxor(10, 8) = 2
bitxor(-10, -8) = 14
```

<a id="bit-sequence-operation-functions"></a>

## ビットシーケンス操作関数

ルールエンジンは、ビットシーケンスを操作するための関数を提供します。例えば、`subbits` は一連のビットを抽出し、指定されたデータ型に変換するために使用します。

::: tip 注意

`binary` 型はバイト列を表します。1バイトは8ビットで構成されるため、バイナリのビット数は8の整数倍である必要があります。`bitstring` 型はビット列を表し、任意のビット数で構成できます。

つまり、すべての `binary` は `bitstring` ですが、逆は必ずしも成り立ちません。

長さが8で割り切れない `bitstring` は、JSONなどの外部形式に直接シリアライズできません。

通常は、整数などの適切な型への変換前の中間値として使用します。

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

バイト列 `Bin` の先頭から長さ `BitNum` のビットを抽出し、ビッグエンディアンの符号なし整数に変換します。`subbits(Bytes, 1, BitNum, 'integer', 'unsigned', 'big')` と同等です。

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

バイト列 `Bin` の位置 `Start`（1始まり）から長さ `BitNum` のビットを抽出し、ビッグエンディアンの符号なし整数に変換します。`subbits(Bytes, Start, BitNum, 'integer', 'unsigned', 'big')` と同等です。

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

バイト列 `Bin` の位置 `Start`（1始まり）から長さ `BitNum` のビットを抽出し、指定されたバイト順序 `Endianness` と符号属性 `Signedness` に従い、指定データ型 `OutputType` に変換します。

`OutputType` の値：

- bits: bitstringの略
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

<a id="encoding-and-decoding-functions"></a>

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

オプションパラメータを伴うこの関数はEMQX 6.0.2で導入されました。

:::

`Data` をBase64形式からデコードします。オプションパラメータでデコードの動作を制御できます。

**Options:**

- **`no_padding`**：パディング文字（`=`）を想定せずにデコードします。パディングが省略されたBase64文字列を扱う場合に便利です。
- **`urlsafe`**：URLセーフなBase64形式を使用して入力をデコードします（`+` と `/` の代わりに `-` と `_` を想定します）。

これらのオプションは個別に使用することも、組み合わせることもできます。組み合わせた場合、順序は結果に影響しません。

**Examples:**

```sql
-- Decode URL-safe base64
SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"

-- Decode unpadded URL-safe base64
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

オプションパラメータを伴うこの関数はEMQX 6.0.2で導入されました。

:::

`Data` をBase64形式にエンコードします。オプションパラメータでエンコードの動作を制御できます。

**Options:**

- **`no_padding`**：パディング文字（`=`）を付けずにエンコードします。エンコードされた文字列からパディングを除去する必要がある場合に便利です。
- **`urlsafe`**：URLセーフなBase64形式を使用します。`+` と `/` の代わりに `-` と `_` を使用してデータをエンコードするため、結果を追加のエスケープなしでURLに埋め込めます。

これらのオプションは個別に使用することも、組み合わせることもできます。組み合わせた場合、順序は結果に影響しません。

**Examples:**

```sql
-- Encode without padding
SELECT base64_encode(payload, 'no_padding') as encoded FROM "t/#"

-- Encode with URL-safe characters
SELECT base64_encode(payload, 'urlsafe') as encoded FROM "t/#"

-- Encode with both options (no padding and URL-safe)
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

バイナリデータを16進文字列に変換します。例：

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="hexstr2bindata-string---binary"></a>

### hexstr2bin(Data: string) -> binary

16進文字列をバイナリデータに変換します。例：

```text
unzip(hexstr2bin('CB48CDC9C90700')) = 'hello'
```

<a id="sqlserver_bin2hexstrdata-binary-string---string"></a>

### sqlserver_bin2hexstr(Data: binary | string) -> string

任意のバイナリデータをMicrosoft SQL Serverのバイナリ型に変換します。`0x` プレフィックス付きのHEXエンコード文字列を返します。

::: tip 注意

Microsoft SQL Serverの `CONVERT` 関数と組み合わせて、UTF-16リトルエンディアンエンコードされたUnicode文字列をUTF-8非対応のSQL Serverバージョンに書き込む際に使用可能です。

:::

```
sqlserver_bin2hexstr('hello') = '0x68656C6C6F'
sqlserver_bin2hexstr(str_utf16_le('hello')) = '0x680065006C006C006F00'
sqlserver_bin2hexstr(str_utf16_le('你好')) = '0x604F7D59'
```

<a id="schema-registry-functions"></a>

### スキーマレジストリ関数

`schema_encode` を使用してマップを [Protobuf (Protocol Buffers)](https://developers.google.com/protocol-buffers) または [Avro](https://avro.apache.org/) のバイナリデータにエンコードし、`schema_decode` を使用してそのバイナリデータをマップにデコードします。どちらの関数も、[スキーマレジストリ](schema-registry.md)に登録されたスキーマを使用します。

<a id="schema_encodeschemaid-string-data-map---binary"></a>

### schema_encode(SchemaID: string, Data: map) -> binary

指定したAvroスキーマで `Data` をエンコードします。スキーマレジストリでスキーマを作成しIDを取得してください。

<a id="schema_encodeschemaid-string-data-map-msgtype-string---binary"></a>

### schema_encode(SchemaID: string, Data: map, MsgType: string) -> binary

指定したProtobufスキーマで `Data` をエンコードします。スキーマレジストリでスキーマを作成しIDを取得してください。`MsgType` はProtobufスキーマ内のメッセージタイプを指定します。

<a id="schema_decodeschemaid-string-bin-binary---map"></a>

### schema_decode(SchemaID: string, Bin: binary) -> map

指定したAvroスキーマで `Bin` をデコードします。スキーマレジストリでスキーマを作成しIDを取得してください。

<a id="schema_decodeschemaid-string-bin-binary-msgtype-string---map"></a>

### schema_decode(SchemaID: string, Bin: binary, MsgType: string) -> map

指定したProtobufスキーマで `Bin` をデコードします。スキーマレジストリでスキーマを作成しIDを取得してください。`MsgType` はProtobufスキーマ内のメッセージタイプを指定します。

<a id="sparkplug-b-functions"></a>

### **Sparkplug B関数**

EMQXはSparkplug Bメッセージのデコード・エンコード用の特別な関数（`spb_decode` と `spb_encode`）も備えています。詳細は [Sparkplug B](sparkplug.md) を参照してください。

<a id="date-and-time-conversion-functions"></a>

## 日時変換関数

<a id="date_to_unix_tsunit-string-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, FormatString: string, DateTimeString: string) -> integer

日時文字列 `DateTimeString` をフォーマット文字列 `FormatString` に従って解析し、Unix時間に変換します。時間単位は `Unit` で指定します。

利用可能な `Unit` は `second`、`millisecond`、`microsecond`、`nanosecond` です。

`FormatString` で使用可能なプレースホルダーは以下の通りです：

| プレースホルダー | 意味 | 値の範囲 |
| ----------- | ------- | ------------|
| `%Y` | 4桁の年 | 0000 - 9999 |
| `%m` | 2桁の月 | 01 - 12 |
| `%d` | 2桁の日 | 01 - 31 |
| `%H` | 2桁の24時間表記の時 | 00 - 24 |
| `%M` | 2桁の分 | 00 - 59 |
| `%S` | 2桁の秒 | 00 - 59 |
| `%N` | ナノ秒 | 000000000 - 999999999 |
| `%6N` | マイクロ秒（ナノ秒の上位6桁） | 000000 - 999999 |
| `%3N` | ミリ秒（ナノ秒の上位3桁） | 000 - 999 |
| `%z` | タイムゾーンオフセット（`±hhmm`） | -1159 - +1159 |
| `%:z` | タイムゾーンオフセット（`±hh:mm`） | -11:59 - +11:59 |
| `%::z` | タイムゾーンオフセット（`±hh:mm:ss`） | -11:59:59 - +11:59:59 |

例：

```text
date_to_unix_ts('second', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00+08:00') = 1708671600
```

<a id="date_to_unix_tsunit-string-offset-string-integer-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, Offset: string | integer, FormatString: string, DateTimeString: string) -> integer

`DateTimeString` にタイムゾーンオフセットが含まれない場合、`Offset` で手動指定できます。その他は `date_to_unix_ts/3` と同様です。`Offset` は文字列または秒数の整数で指定可能です。

文字列の場合、以下の形式が使えます：

- `Z` または `z`：UTCオフセット00:00
- `±hh[:mm][:ss]` または `±hh[mm][ss]`：UTCからの正負の時間オフセット
- `local`：システムのローカルタイムゾーンのオフセット

例：

```text
date_to_unix_ts('second', '+08:00', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708671600
date_to_unix_ts('second', 'Z', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 07:00:00') = 1708671600
date_to_unix_ts('second', 14400, '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708686000
```

<a id="format_dateunit-string-offset-string-integer-formatstring-string-time-integer---string"></a>

### format_date(Unit: string, Offset: string | integer, FormatString: string, Time: Integer) -> string

Unix時間 `Time` を指定フォーマットの日時文字列に変換します。`Unit` はUnix時間の単位、`Offset` は出力日時のタイムゾーンオフセット、`FormatString` は出力日時のフォーマットを表します。

`date_to_unix_ts/3, 4` と同様の値が使用可能です。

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

`now_rfc3339/0` と同様ですが、`Unit` で時間単位を指定できます。`second`、`millisecond`、`microsecond`、`nanosecond` をサポートします。例：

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

`now_timestamp/0` と同様ですが、`Unit` で時間単位を指定できます。`second`、`millisecond`、`microsecond`、`nanosecond` をサポートします。例：

```text
now_timestamp('microsecond') = 1708913828814315
```

<a id="rfc3339_to_unix_tsdatetimestring-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string) -> integer

RFC3339準拠の日時文字列をUnixタイムスタンプに変換します。`2024-02-23T15:56:30Z` は代表的なRFC3339日時文字列であり、2024年2月23日15時56分30秒（UTC）を表します。

例：

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30Z') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30+08:00') = 1708674990
```

<a id="rfc3339_to_unix_tsdatetimestring-string-unit-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string, Unit: string) -> integer

`rfc3339_to_unix_ts/1` と同様ですが、`Unit` で返すUnixタイムスタンプの単位を指定できます。`second`、`millisecond`、`microsecond`、`nanosecond` をサポートします。例：

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'second') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'millisecond') = 1708703790870
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'microsecond') = 1708703790870000
rfc3339_to_unix_ts('2024-02-23T15:56:30.535904509Z', 'nanosecond') = 1708703790535904509
```

<a id="timezone_to_offset_secondsoffset-string---integer"></a>

### timezone_to_offset_seconds(Offset: string) -> integer

タイムゾーンオフセット文字列を秒数の整数に変換します。以下の形式をサポートします：

- `Z` または `z`：UTCオフセット00:00
- `±hh[:mm][:ss]` または `±hh[mm][ss]`：UTCからの正負の時間オフセット
- `local`：システムのローカルタイムゾーンのオフセット

例：

```text
timezone_to_offset_seconds('Z') = 0
timezone_to_offset_seconds('+08:00') = 28800
timezone_to_offset_seconds('local') = 28800
```

<a id="unix_ts_to_rfc3339time-integer---string"></a>

### unix_ts_to_rfc3339(Time: integer) -> string

秒単位のUnixタイムスタンプをシステムのローカルタイムゾーンを用いてRFC3339準拠の日時文字列に変換します。例：

```text
unix_ts_to_rfc3339(1708671600) = '2024-02-23T15:00:00+08:00'
```

<a id="unix_ts_to_rfc3339time-integer-unit-string---string"></a>

### unix_ts_to_rfc3339(Time: integer, Unit: string) -> string

`unix_ts_to_rfc3339/1` と同じですが、`Unit` で時間単位を指定できます。`second`、`millisecond`、`microsecond`、`nanosecond` に対応しています。例：

```text
unix_ts_to_rfc3339(1708671600766, 'millisecond') = '2024-02-23T15:00:00.766+08:00'
```

<a id="mongodb-time-functions"></a>

### MongoDB日時関数

<a id="mongo_date---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date() -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

現在時刻をMongoDBのISODate型または文字列で返します。MongoDB関連のアクションやSQLテストでのみサポートされ、SQLテストでは文字列（例：`ISODate("2024-02-23T15:00:00.123Z")`）を返します。文字列以外の戻り値は他関数の入力としては現在サポートされていません。

例：

```text
mongo_date() = 'ISODate("2024-02-23T15:00:00.123Z")'
```

<a id="mongo_datetimestamp-integer---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

指定したミリ秒単位UnixタイムスタンプをMongoDBのISODate型または文字列に変換します。その他は `mongo_date/0` と同様です。

例：

```text
mongo_date(now_timestamp('millisecond')) = 'ISODate(2024-02-23T15:48:57.871Z)'
```

<a id="mongo_datetimestamp-integer-unit-string---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer, Unit: string) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

指定したUnixタイムスタンプをMongoDBのISODate型または文字列に変換します。`Unit` で入力タイムスタンプの単位を指定できます。その他は `mongo_date/0` と同様です。

`Unit` の値：

- `second`
- `millisecond`
- `microsecond`
- `nanosecond`

例：

```text
mongo_date(now_timestamp('microsecond'), 'microsecond') = 'ISODate(2024-02-23T15:51:01.232Z)'
```

<a id="uuid-functions"></a>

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

<a id="system-function"></a>

## システム関数

<a id="getenvname"></a>

### Getenv(Name)

環境変数 `Name` の値を返します。以下の制約があります：

- OS環境変数を読み取る際に `EMQXVAR_` プレフィックスが付加されます。例えば、`getenv('FOO_BAR')` は `EMQXVAR_FOO_BAR` を読み取ります。
- OS環境変数から読み込まれた値は不変です。

<a id="conditional-functions"></a>

## 条件関数

<a id="coalescevalue1-any-value2-any---any"></a>

### coalesce(Value1: any, Value2: any) -> any

`Value1` がnullでなければ `Value1` を返し、それ以外の場合は `Value2` を返します。3つ以上の値をチェックするには、単一の配列を `coalesce(Values: array) -> any` に渡します。この関数は最初のnullでない要素を返し、配列が空またはnullのみの場合はnullを返します。例えば `coalesce([payload.value, payload.fallback, 0])` を使用します。
これは、データフィールドがnullかどうかを確認し、デフォルト値に置き換える場合に便利です。

例えば、`coalesce(payload.value, 0)` は `payload.value` がnullでなければその値を返し、それ以外の場合は `0` を返します。
SQL式 `CASE WHEN is_null(payload.value) THEN 0 ELSE payload.value END` と同等ですが、より簡潔です。

::: tip 注意

EMQXルールSQLでは、null値の文字列表現はデフォルトで `'undefined'` です。

:::

<a id="coalesce_nevalue1-any-value2-any---any"></a>

### coalesce_ne(Value1: any, Value2: any) -> any

`coalesce` と同様ですが、`Value1` がnullまたは空文字列の場合は `Value2` を返します。

::: tip 注意

EMQXルールSQLでは、null値の文字列表現はデフォルトで `'undefined'` です。

:::
