---
description: "Look up EMQX rule SQL function signatures, constraints, version boundaries, and transformation examples."
---

# Built-in SQL Functions

Use these functions in rule SQL expressions to transform selected fields and filter messages. Signatures, constraints, version boundaries, and examples are grouped by task:

- [Mathematical](#mathematical-functions)
- [Data Type Judgment](#data-type-judgment-functions)
- [Data Type Conversion](#data-type-conversion-functions)
- [String Operations](#string-operation-functions)
- [Map Operations](#map-operation-functions)
- [Array Operations](#array-operation-functions)
- [Hashing](#hashing-functions)
- [Compression and Decompression](#compression-and-decompression-functions)
- [Bit Operations](#bit-operation-functions)
- [Bit Sequence Operations](#bit-sequence-operation-functions)
- [Encoding and Decoding](#encoding-and-decoding-functions)
- [Date and Time Conversion](#date-and-time-conversion-functions)
- [UUID Functions](#uuid-functions)
- [System Function](#system-function)
- [Conditional Functions](#conditional-functions)

To call your own functions from Rule SQL, use the [Rule SQL User-Defined Functions (UDF) plugin](../../../guides/extensions/plugin-catalog/6.3/emqx-rule-udf.md).

Read function signatures as `name(argument: type) -> return type`. A vertical bar means that more than one type is accepted:

```text
FuncName(Arg 1: Type 1 | ..., ...) -> Type 1 | ...
```

For instance, `acos(X: integer | float) -> float` implies that the data type of argument `X` can be either integer or float, and the return value's data type is float.

Be aware that if the provided argument exceeds the stipulated range or employs an unsupported data type, it will result in the current SQL execution failing, incrementing the failure count by one.

::: tip Note

1. Some escape sequences need to be unescaped when used, see [unescape function](#unescapestring-string---string).
2. Since EMQX 5.0 version, EMQX also supports using  [jq Syntax](https://jqlang.org/manual/) for complex data transformation, you may read the [jq Function](../rules/jq.md) section for more information.

:::

## Mathematical Functions

EMQX supports a wide range of mathematical functions:

- Trigonometric and hyperbolic functions, include sin, cos, tan, asin, acos, atan, sinh, cosh, tanh, asinh, acosh, atanh.
- Numerical functions, include abs, ceil, floor, round, sqrt, fmod.
- Exponential and logarithmic functions, include exp, power, log, log10, log2.

<a id="absx-integer---integer"></a>

### abs(X: integer) -> integer

Returns the absolute value of integer `X`. Example:

```text
abs(-12) = 12
```

::: tip Note

This function accepts integers. Passing a floating-point argument raises a SQL function argument error.

:::

<a id="acosx-integer-float---float"></a>

### acos(X: integer | float) -> float

Returns the arc cosine of `X`, expressed in radians. The range of `X` is `[-1, 1]`. Example:

```text
acos(0.5) = 1.0471975511965976
```

<a id="acoshx-integer-float---float"></a>

### acosh(X: integer | float) -> float

Returns the hyperbolic arccosine of `X`, expressed in radians. `X` must be greater than or equal to 1. Example:

```text
acosh(1.5) = 0.9624236501192069
```

<a id="asinx-integer-float---float"></a>

### asin(X: integer | float) -> float

Returns the arc sine of `X`, expressed in radians. The range of `X` is `[-1, 1]`. Example:

```text
asin(0.5) = 0.5235987755982988
```

<a id="asinhx-integer-float---float"></a>

### asinh(X: integer | float) -> float

Returns the hyperbolic arcsine of `X`. Example:

```text
asinh(0.5) = 0.48121182505960347
```

<a id="atanx-integer-float---float"></a>

### atan(X: integer | float) -> float

Returns the arc tangent of `X`, expressed in radians. Example:

```text
atan(0.5) = 0.46364760900080615
```

<a id="atanhx-integer-float---float"></a>

### atanh(X: integer | float) -> float

Returns the hyperbolic arctangent of `X`, where `X` ranges between `(-1, 1)`. Example:

```text
atanh(0.5) = 0.5493061443340549
```

<a id="ceilx-integer-float---integer"></a>

### ceil(X: integer | float) -> integer

Rounds upward, yielding the smallest integer greater than or equal to the given `X`. Example:

```text
ceil(0.8) = 1
```

<a id="cosx-integer-float---float"></a>

### cos(X: integer | float) -> float

Returns the cosine of the angle `X` expressed in radians. Example:

```text
cos(0.5) = 0.8775825618903728
```

<a id="coshx-integer-float---float"></a>

### cosh(X: integer | float) -> float

Returns the hyperbolic cosine of `X`. Example:

```text
cosh(0.5) = 1.1276259652063807
```

<a id="expx-integer-float---float"></a>

### exp(X: integer | float) -> float

Returns the natural number e to the power of `X`, i.e., `e^X`. Example:

```text
exp(1) = 2.718281828459045
```

<a id="floorx-integer-float---integer"></a>

### floor(X: integer | float) -> integer

Returns the largest integer less than or equal to the given `X`. Example:

```text
floor(3.6) = 3
```

<a id="fmodx-integer-float-y-integer-float---float"></a>

### fmod(X: integer | float, Y: integer | float) -> float

Returns the remainder of `X` divided by `Y` as a floating-point number. Example:

```text
fmod(6.5, 2.5) = 1.5
```

<a id="logx-integer-float---float"></a>

### log(X: integer | float) -> float

Returns the natural logarithm of the number `X`, where `X` must be greater than 0. Example:

```text
log(7.38905609893065) = 2.0
```

<a id="log10x-integer-float---float"></a>

### log10(X: integer | float) -> float

Returns the logarithm base 10 of the number `X`, where `X` must be greater than 0. Example:

```text
log10(100) = 2.0
```

<a id="log2x-integer-float---float"></a>

### log2(X: integer | float) -> float

Returns the logarithm base 2 of the number `X`, where `X` must be greater than 0. Example:

```text
log2(8) = 3.0
log2(8.5) = 3.0874628412503395
```

<a id="roundx-integer-float---integer"></a>

### round(X: integer | float) -> integer

Rounds the number `X` to the nearest integer. Example:

```text
round(4.5) = 5
```

<a id="powerx-integer-float-y-integer-float---float"></a>

### power(X: integer | float, Y: integer | float) -> float

Returns `X` to the power of `Y`, i.e., `X^Y`. Example:

```text
power(2, 3) = 8.0
```

### random() -> float

Returns a random floating-point number in the range `[0, 1)`. Example:

```text
random() = 0.5400050092601868
```

<a id="sinx-integer-float---float"></a>

### sin(X: integer | float) -> float

Returns the sine of angle `X`, expressed in radians. Example:

```text
sin(0.5) = 0.479425538604203
```

<a id="sinhx-integer-float---float"></a>

### sinh(X: integer | float) -> float

Returns the hyperbolic sine of `X`. Example:

```text
sinh(0.5) = 0.5210953054937474
```

<a id="sqrtx-integer-float---float"></a>

### sqrt(X: integer | float) -> float

Returns the square root of the number `X`. Example:

```text
sqrt(9) = 3.0
```

<a id="tanx-integer-float---float"></a>

### tan(X: integer | float) -> float

Returns the tangent of angle `X` (expressed in radians). Example:

```text
tan(0.5) = 0.5463024898437905
```

<a id="tanhx-integer-float---float"></a>

### tanh(X: integer | float) -> float

Returns the hyperbolic tangent of `X`. Example:

```text
tanh(0.5) = 0.46211715726000974
```

## Data Type Judgment Functions

Data type judgment functions can be used to check the data type of a specified field and indicate whether the field conforms to the specified data type through a boolean value.

<a id="is_arrayterm-any---boolean"></a>

### is_array(Term: any) -> boolean

> 'any' signifies all data types.

Determine whether `Term` is of array type. Example:

```text
is_array([1, 2]) = true
is_array(json_decode('[{"value": 1}]')) = true
is_array(json_decode('{"value": 1}')) = false
is_array(0.5) = false
is_array('[1, 2]') = false
```

<a id="is_boolterm-any---boolean"></a>

### is_bool(Term: any) -> boolean

Determine whether `Term` is of boolean type. Example:

```text
is_bool(true) = true
is_bool(false) = false
is_bool('true') = false
```

<a id="is_floatterm-any---boolean"></a>

### is_float(Term: any) -> boolean

Determine whether `Term` is of float type. Example:

```text
is_float(123.4) = true
is_float(123) = false
```

<a id="is_intterm-any---boolean"></a>

### is_int(Term: any) -> boolean

Determine whether `Term` is of integer type. Example:

```text
is_int(123) = true
is_int(123.4) = false
```

<a id="is_mapterm-any---boolean"></a>

### is_map(Term: any) -> boolean

Determine whether `Term` is of map type. Example:

```text
is_map(json_decode('{"value": 1}')) = true
is_map(json_decode('[{"value": 1}]')) = false
```

<a id="is_nullterm-any---boolean"></a>

### is_null(Term: any) -> boolean

Determine whether the variable `Term` is undefined.
This function is used to determine whether a variable is assigned a value, but the value can be JSON `null`.

Example:

```sql
is_null(this_is_an_unassigned_variable) = true
is_null(map_get('b', json_decode('{"a": 1}'))) = true
is_null(map_get('b', json_decode('{"b": null}'))) = false
```

<a id="is_null_varterm-any---boolean"></a>

### is_null_var(Term: any) -> boolean

Determine whether the variable `Term` is undefined, or `null`.
Example:

```sql
is_null_var(this_is_an_unassigned_variable) = true
is_null_var(map_get('b', json_decode('{"a": 1}'))) = true
is_null_var(map_get('b', json_decode('{"b": null}'))) = true
```

<a id="is_not_null_varterm-any---boolean"></a>

### is_not_null_var(Term: any) -> boolean

The inverse of `is_null_var`, determine whether the variable `Term` is defined and not `null`.

<a id="is_numterm-any---boolean"></a>

### is_num(Term: any) -> boolean

Determine whether `Term` is of integer or float type. Example:

```text
is_num(123) = true
is_num(123.4) = true
is_num('123') = false
```

<a id="is_strterm-any---boolean"></a>

### is_str(Term: any) -> boolean

Determine whether `Term` is of string type. Example:

```text
is_str('123') = true
is_str(123) = false
```

<a id="is_emptyarray-or-map---boolean"></a>

### is_empty(Array or Map) -> boolean

Determine whether an `Array` or a `Map` is empty. Example:

```text
is_empty(json_decode('{}')) = true
is_empty('{}') = true
is_empty('{"key" : 1}') = false
is_empty(map_get('key', '{"key" : []}')) = true
is_empty(map_get('key', '{"key" : [1]}')) = false
```

## Data Type Conversion Functions

<a id="boolterm-boolean-integer-string---boolean"></a>

### bool(Term: boolean | integer | string) -> boolean

Convert `Term` to a boolean. `Term` can only be boolean type, integer type with 0 and 1, or string type with true and false.

Example:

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

Convert `Term` to a float.

if the type of `Term` is string, scientific notation can be used, such as `float('3.14e4')`. The float type supports up to 16 significant digits. When the valid digits of the floating-point number represented by the string 'Term' exceed 16, rounding errors may occur in the conversion.

Example:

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

Convert `Term` to a floating-point number containing at most `Decimals` digits after the decimal point, with the range of `Decimals` being `(0, 253]`. The other behavior is the same as `float/1`. Example:

```text
float('3.1415926', 3) = 3.142
float('0.000012345', 5) = 0.00001
```

<a id="float2strfloat-float-decimals-integer---string"></a>

### float2str(Float: float, Decimals: integer) -> string

Convert the floating-point number `Float` to a string, at most containing `Decimals` digits following the decimal point, with trailing zeros being truncated. The range for `Decimals` is `[0, 253]`. If the significant digits of `Float` exceed 16, rounding errors may occur during the conversion.

Since floating-point numbers cannot be stored precisely in computers, when `Decimals` is greater than the number of decimal places in `Float` (including leading zeros), `float2str` may return a decimal representation of the binary approximation of `Float`.

Example:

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

Convert `Term` into an integer.

When `Term` is a boolean, true will be converted to the number 1, and false will be converted to the number 0.

When `Term` is a float, `Term` will be rounded down, converting it into the largest integer less than or equal to `Term`.

When `Term` is a string, `Term` must contain at least one numerical character, can possess an optional prefix composed of a single `+` or `-` character, and leading zeros will be disregarded. Mathematical notation representation is supported.

When `Term` is an integer, `Term` will be returned as is.

Example:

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

Convert any type of `Term` into a string.

When `Term` is a map or array, the `str` function will attempt encode `Term` using JSON.

When `Term` is a float, the `str` function will return the corresponding string, truncating any zeros at the end. The returned string will house a maximum of 10 digits post decimal point. To return more decimal places, please use the `float2str` function.

Example:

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

Convert any `Term` into a string encoded in UTF-8.

The behavior is identical to `str(Any)` in all other respects.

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

Converts any `Term` to a UTF-16 little-endian encoded binary string.

::: tip Note

UTF-16 little-endian encoded strings may not display properly in JSON objects. They are typically treated as binary data in EMQX. To convert them into a readable string of hexadecimal digits, use the `bin2hexstr` function.
This encoding is generally used in systems like Microsoft SQL Server that rely on little-endian UTF-16 encoding.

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

## String Operation Functions

String functions can be used for case transformations, space removal, substring extraction, replacement, escaping/unescaping, and other operations.

<a id="asciichar-string---integer"></a>

### ascii(Char: string) -> integer

Returns the ASCII code corresponding to character `Char`. If `Char` contains multiple characters, only the code for the first character is returned. Example:

```text
ascii('a') = 97
ascii('abc') = 97
```

<a id="concatstr1-string-str2-string---string"></a>

### concat(Str1: string, Str2: string) -> string

Concatenates `Str1` and `Str2` into a single string. Example:

```text
concat('Name:', 'John') = 'Name:John'
```

<a id="findstring-string-searchpattern-string---string"></a>

### find(String: string, SearchPattern: string) -> string

Searches for the substring `SearchPattern` in `String`, deletes all content before `SearchPattern` in `String`, and returns the remaining part of the string. If `SearchPattern` is not found, an empty string will be returned. This function is equivalent to `find(String, SearchPattern, 'leading')`.

Example:

```text
find('..., Value: 1.2', 'Value:') = 'Value: 1.2'
find('..., Value: 1.2', 'Data') = ''
```

<a id="findstring-string-searchpattern-string-direction-string---string"></a>

### find(String: string, SearchPattern: string, Direction: string) -> string

Same as `find/2`, but allows the specification of the direction of the search for the substring `SearchPattern` using `Direction`. Example:

```text
find('Front, Middle, End', ', ', 'leading') = ', Middle, End'
find('Front, Middle, End', ', ', 'trailing') = ', End'
```

<a id="join_to_stringsep-string-array-array---string"></a>

### join_to_string(Sep: string, Array: array) -> string

Joins the elements of `Array` into a single string using the separator `Sep`. Example:

```text
join_to_string(', ', ['a', 'b', 'c']) = 'a, b, c'
```

<a id="lowerstring-string---string"></a>

### lower(String: string) -> string

Converts uppercase letters in the string `String` to lowercase. Example:

```text
lower('Hello') = 'hello'
```

<a id="ltrimstring-string---string"></a>

### ltrim(String: string) -> string

Same as `trim/1`, but only removes leading whitespace characters from the `String`. Example:

```text
ltrim('\t  hello  \n') = 'hello  \n'
ltrim('\t  hello \r\n') = 'hello  \r\n'
```

<a id="padstring-string-length-integer---string"></a>

### pad(String: string, Length: integer) -> string

Pads a `String` with trailing spaces to the specified length. Example:

```text
pad('hello', 8) = 'hello   '
```

<a id="padstring-string-length-integer-direction-string---string"></a>

### pad(String: string, Length: integer, Direction: string) -> string

Same as `pad/2`, but you can use `Direction` to specify the direction of padding. `leading` means filling leading spaces, `trailing` means filling trailing spaces, and `both` means filling both leading and trailing spaces.

When specifying `Direction` as `both`, if the number of spaces to be filled is an odd number, the last space will be filled at the end.

Example:

```text
pad('hello', 8, 'leading') = '   hello'
pad('hello', 8, 'trailing') = 'hello   '
pad('hello', 8, 'both') = ' hello  '
```

<a id="padstring-string-length-integer-direction-string-char-string---string"></a>

### pad(String: string, Length: integer, Direction: string, Char: string) -> string

Same as `pad/3`, but can be padded with the specified grapheme cluster `Char`.

Since the rule engine does not check whether `Char` is a legal grapheme cluster, `Char` will be processed as one character length no matter how many characters it contains. Example:

```text
pad('hello', 8, 'trailing', '!') = 'hello!!!'
pad('hello', 8, 'trailing', '\r\n') = 'hello\r\n\r\n\r\n'
pad('hello', 8, 'trailing', 'abc') = 'helloabcabcabc'
```

<a id="regex_matchstring-string-expression-string---boolean"></a>

### regex_match(String: string, Expression: string) -> boolean

Determine whether the string `String`matches the regular expression `Expression`. Example:

```text
regex_match('123', '^\d+$') = true
regex_match('a23', '^\d+$') = false
```

<a id="regex_replacestring-string-expression-string-replacement-string---string"></a>

### regex_replace(String: string, Expression: string, Replacement: string) -> string

Use string `Replacement` to replace the portion of `String` that matches the regular expression `Expression`. If no matching part is found, the original `String` will be returned. Example:

```text
regex_replace('hello 123', '\d+', 'world') = 'hello world'
regex_replace('a;b; c', ';\s*', ',') = 'a,b,c'
```

<a id="regex_extractstring-string-expression-string---string"></a>

### regex_extract(String: string, Expression: string) -> [string]

::: tip Note

This function has been introduced since EMQX v5.7.1.

:::

This function non-global searches for the regular expression pattern with capture groups in the given string.
It can be used to extract parts of a string based on a regular expression, excluding the complete match itself.

If matches are found, it returns a list of all captured groups from these matches. If no matches are found or there are no groups captured, it returns an empty list.

Examples:

```text
regex_extract('Number: 12345', '(\d+)') -> ['12345']
regex_extract('Hello, world!', '(\w+).*\s(\w+)') -> ['Hello', 'world']
regex_extract('No numbers here!', '(\d+)') -> []
regex_extract('Date: 2021-05-20', '(\d{4})-(\d{2})-(\d{2})') -> ['2021', '05', '20']
```

<a id="replacestring-string-searchpattern-string-replacement-string---string"></a>

### replace(String: string, SearchPattern: string, Replacement: string) -> string

Replaces all `SearchPatterns` in `String` with `Replacement`. Example:

```text
replace('ab..cd..ef', '..', '**') = 'ab**cd**ef'
replace('ab..cd..ef', '..', '') = 'abcdef'
```

<a id="replacestring-string-searchpattern-string-replacement-string-where-string---string"></a>

### replace(String: string, SearchPattern: string, Replacement: string, Where: string) -> string

Replaces occurrences of `SearchPattern` in `String` with `Replacement`.

`Where` has the following possible values:

- `all`: Replace all `SearchPatterns`, equivalent to `replace/3`.
- `leading`: Replaces only the leading `SearchPattern`.
- `trailing`: Replace only the trailing `SearchPattern`.

Example:

```text
replace('ab..cd..ef', '..', '**', 'all') = 'ab**cd**ef'
replace('ab..cd..ef', '..', '**', 'leading') = 'ab**cd..ef'
replace('ab..cd..ef', '..', '**', 'trailing') = 'ab..cd**ef'
```

<a id="reversestring-string---string"></a>

### reverse(String: string) -> string

Reverse a string. Example:

```text
reverse('hello') = 'olleh'
```

<a id="rm_prefixstring-string-prefix-string---string"></a>

### rm_prefix(String: string, Prefix: string) -> string

Removes the prefix `Prefix` from the string `String`. If `String` does not start with `Prefix`, the original `String` will be returned. Example:

```text
rm_prefix('foo/bar', 'foo/') = 'bar'
rm_prefix('foo/bar', 'xxx/') = 'foo/bar'
```

<a id="rtrimstring-string---string"></a>

### rtrim(String: string) -> string

Same as `trim/1`, but only removes trailing whitespace characters from the `String`. Example:

```text
rtrim('\t  hello  \n') = '\t  hello'
rtrim('\t  hello \r\n') = '\t  hello'
```

<a id="splitstring-string-separator-string---array"></a>

### split(String: string, Separator: string) -> array

Splits a `String` into substrings using `Separator` and returns an array of these substrings.

Two or more adjacent `Separators` are not treated as one, so the split result may contain empty strings. `split/2` trims the output results by default and filters out the empty strings. If you want to remain them, please use `split(String, Separator, 'notrim')`.

Separator can be composed of multiple characters, but they will be treated as a whole. If you want to specify multiple delimiting characters at once, please use the `tokens` function.

Example:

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

Same as `split/2`, but you can use `Option` to specify the position of the delimiter that needs to be processed, and whether the empty string needs to be returned.

`Option` has the following possible values:

- `notrim` handles all delimiters in the string, and the returned result may contain empty strings.
- `leading`: Only the leading delimiter is processed, and the returned result does not contain empty strings.
- `leading_notrim`: Only the leading delimiter is processed, and the returned result may contain an empty string.
- `trailing`: Only the trailing delimiter is processed, and the returned result does not contain the empty string.
- `trailing_notrim`: Only the trailing delimiter is processed, and the returned result may contain an empty string.

Example:

```text
split('a;;b;;c', ';', 'notrim') = ['a', '', 'b', '', 'c']
split('a;b;c', ';', 'leading') = ['a', 'b;c']
split('a;b;c', ';', 'trailing') = ['a;b', 'c']
split(';a;b;c', ';', 'leading_notrim') = ['', 'a;b;c']
split('a;b;c;', ';', 'trailing_notrim') = ['a;b;c', '']
```

<a id="sprintfformat---string"></a>

### sprintf(Format, ...) -> string

Returns a string formatted according to `Format`. The `Format` string contains ordinary characters and control sequences used for formatting.

The format of the control sequence is generally: `~F.P.PadModC`.

Character `C` determines the type of control sequence to use. This is the only required field. `F`, `P`, `Pad` and `Mod` are all optional. For a detailed introduction to them, see: <https://www.erlang.org/doc/apps/stdlib/io.html#fwrite-1>.

Example:

```text
sprintf('hello, ~s!', 'steve') = 'hello, steve!'
sprintf('count: ~p~n', 100) = 'count: 100\n'
```

<a id="strlenstring-string---integer"></a>

### strlen(String: string) -> integer

Returns the length of `String`. Example:

```text
strlen('hello') = 5
strlen('hello\n') = 6
```

<a id="substrstring-string-start-integer---string"></a>

### substr(String: string, Start: integer) -> string

Returns all characters in `String` starting from position `Start` to the end of the string. The subscript of the string starts from 0, that is, position 0 corresponds to "h" in the string "hello". Example:

```text
substr('hello', 0) = 'hello'
substr('hello world', 6) = 'world'
```

<a id="substrstring-string-start-integer-length-integer---string"></a>

### substr(String: string, Start: integer, Length: integer) -> string

Returns the substring starting from position `Start` in `String` and having a maximum length of `Length`. The subscript of the string starts from 0. Example:

```text
substr('hello world!', 6, 5) = 'world'
```

<a id="tokensstring-string-separatorlist-string---array"></a>

### tokens(String: string, SeparatorList: string) -> array

Returns a list of substrings of `String` split by the characters in `SeparatorList`.

Two or more adjacent delimiters will be treated as one, so no empty string will occur.

Example:

```text
tokens('a,b;c,d', ',;') = ['a', 'b', 'c', 'd']
tokens('a;;b', ';') = ['a', 'b']
```

<a id="tokensstring-string-separatorliststring-nocrlf-string---array"></a>

### tokens(String: string, SeparatorList:string, NoCRLF: string) -> array

Same as `tokens/2`, but you can specify `NoCRLF` as `nocrlf` to split carriage return and line feed characters at the same time. Example:

```text
tokens('a\rb\nc\r\nd', ';', 'nocrlf') = ['a', 'b', 'c', 'd']
```

<a id="trimstring-string---string"></a>

### trim(String: string) -> string

Removes leading and trailing characters from a `String` that should be considered whitespace, such as spaces, tabs, form feeds, and newline characters. Note that `\r\n` is considered a grapheme cluster in the Unicode standard, so `\r\n` will be deleted altogether. Example:

```text
trim('\t  hello  \n') = 'hello'
trim('\t  hello \r\n') = 'hello'
```

<a id="unescapestring-string---string"></a>

### unescape(String: string) -> string

The unescape function converts escape sequences back to their represented characters. When escape sequences are used in SQL, this function should be used to unescape them first for proper processing.

::: tip Note

This function has been introduced since EMQX v5.7.0.

:::

For example, when the Payload is a newline-separated string:

```text
32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3
87.2
12.3
my-device
```

If you want to split the Payload into an array using `\n`. The following SQL will not execute as expected:

```sql
SELECT split(payload, '\n') as device_info FROM 't/#'
```

Output result:

```json
{
  "device_info": [
    "32A48702-1FA6-4E7C-97F7-8EA3EA48E8A3\n87.2\n12.3\nmy-device"
  ]
}
```

Using the unescape function to unescape `\n`, you can get the desired result:

```sql
SELECT split(payload, unescape('\n')) as device_info FROM 't/#'
```

Output result:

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

**The unescape function supports the following escape sequences:**

- Standard C escape sequences:

  - `\n` for newline (LF)
  - `\t` for horizontal tab (HT)
  - `\r` for carriage return (CR)
  - `\b` for backspace (BS)
  - `\f` for formfeed (FF)
  - `\v` for vertical tab (VT)
  - `\'` for single quote (')
  - `\"` for double quote (")
  - `\\` for backslash ()
  - `\?` for question mark (?)
  - `\a` for alert (bell, BEL)

- Hexadecimal escape codes:

  - `\xH...` where `H...` is one or more hexadecimal digits (0-9, A-F, a-f), allowing for the encoding of arbitrary utf32 characters.

If an escape sequence is not recognized, or if the hexadecimal escape does not form a valid Unicode character, the function throws an exception.

<a id="upperstring-string---string"></a>

### upper(String: string) -> string

Converts lowercase letters in a `String` to uppercase letters. Example:

```text
upper('hello') = 'HELLO'
```

## Map Operation Functions

<a id="map_getkey-string-map-map---any"></a>

### map_get(Key: string, Map: map) -> any

Returns the value of the specified `Key` in the `Map`, or `undefined` if the `Key` does not exist in the Map. Example:

```text
map_get('msg', json_decode('{"msg": "hello"}')) = 'hello'
map_get('data', json_decode('{"msg": "hello"}')) = undefined
```

<a id="map_getkey-string-map-map-default-any---any"></a>

### map_get(Key: string, Map: map, Default: any) -> any

Same as `map_get/2`, but when `Key` does not exist, the specified `Default` will be returned. Example:

```text
map_get('data', json_decode('{"msg": "hello"}'), '') = ''
map_get('value', json_decode('{"data": [1.2, 1.3]}'), []) = []
```

<a id="map_keysmap-map---array"></a>

### map_keys(Map: map) -> array

Returns an array of all keys in the `Map`. Example:

```text
map_keys(json_decode('{"a": 1, "b": 2}')) = ['a', 'b']
```

<a id="maptab_lookuptable-string-key-string-integer---map-undefined"></a>

### maptab_lookup(Table: string, Key: string | integer) -> map | undefined

::: tip Note

This function is available starting from EMQX 6.1.5. It is available only after the EMQX Mapping Tables plugin is installed and started.

:::

Looks up a row in a mapping table managed by the [EMQX Mapping Tables Plugin](../../../guides/extensions/plugin-catalog/6.3/emqx-maptabs.md). It returns the row's value map, or `undefined` when the table does not exist, the key does not exist, or the key type does not match.

Key matching uses exact term equality without type conversion. For example, the integer key `50` and the string key `'50'` are different keys.

Example:

```text
maptab_lookup('signals', 1) = json_decode('{"signal_name":"temperature_c","start_bit":17,"length":8,"type":"integer","signedness":"signed","endian":"big"}')
maptab_lookup('signals', 3) = undefined
```

<a id="maptab_lookuptable-string-key-string-integer-defaultrow-map---map"></a>

### maptab_lookup(Table: string, Key: string | integer, DefaultRow: map) -> map

Same as `maptab_lookup/2`, but returns the specified `DefaultRow` when the lookup misses. Build the default row with `map_new()`, `map_put(...)`, or `json_decode('{...}')`.

When you use the returned row as input to another function, provide all fields required by that function. An empty default row such as `map_new()` still leaves its fields as `undefined`.

Example:

```text
maptab_lookup('signals', 3, json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')) = json_decode('{"signal_name":"Unknown","start_bit":17,"length":48,"type":"bits","signedness":"unsigned","endian":"big"}')
```

<a id="maptab_lookuptable-string-key-string-integer-field-string---any-undefined"></a>

### maptab_lookup(Table: string, Key: string | integer, Field: string) -> any | undefined

Looks up one field in the matched row. It returns the field value, or `undefined` when the table, key, or field does not exist, or when the key type does not match.

Example:

```text
maptab_lookup('signals', 1, 'signal_name') = 'temperature_c'
maptab_lookup('signals', 3, 'signal_name') = undefined
```

<a id="maptab_lookuptable-string-key-string-integer-field-string-default-any---any"></a>

### maptab_lookup(Table: string, Key: string | integer, Field: string, Default: any) -> any

Same as `maptab_lookup(Table, Key, Field)`, but returns the specified `Default` when the lookup misses.

Example:

```text
maptab_lookup('signals', 3, 'signal_name', 'Unknown') = 'Unknown'
```

When you use `maptab_lookup` inside `FOREACH`, guard field access for rows that can miss. For example, if `maptab_lookup('signals', item_id)` returns `undefined`, passing fields such as `sig.start_bit` to `subbits` causes the whole SQL execution for that message to fail. Use `CASE WHEN is_map(sig)` or provide a complete default row.

<a id="map_putkey-string-value-any-map-map---map"></a>

### map_put(Key: string, Value: any, Map: map) -> map

Insert the `Key` and associated `Value` into the `Map` and return the updated map. If the `Key` already exists in the original `Map`, the old associated value will be replaced with the new Value. Example:

```text
map_get('b', map_put('b', 1, json_decode('{"a": 1}'))) = 1
map_get('a', map_put('a', 2, json_decode('{"a": 1}'))) = 2
```

<a id="map_to_redis_hset_argsmap---list"></a>

### map_to_redis_hset_args(Map) -> list

::: tip Note

This function has been introduced since EMQX v5.7.1.

:::

This function transforms a map into a list of field names and values, used for formatting the Redis `HSET` (or `HMSET`) command.

The conversion is specified by a rule such as `SELECT map_to_redis_hset_args(payload.value) as hset_fields FROM "t/1"`. This prepares the `hset_fields` variable for integration into a Redis action command template, formatted as `HMSET name1 ${hset_fields}`.

For instance, if `payload.value` is the map `{"a" : 1, "b": 2}`, the resulting command could be `HMSET name1 b 2 a 1`. Note that the order of the fields in the map is non-deterministic.

<a id="map_to_entriesmap-map---array"></a>

### map_to_entries(Map: map) -> array

Converts a `Map` into an array of objects containing `key` and `value` fields. Example:

```text
map_to_entries(json_decode('{"a": 1, "b": 2}')) = [{"key": "a", "value": 1},{"key": "b", "value": 2}]
```

<a id="map_valuesmap-map---array"></a>

### map_values(Map: map) -> array

Returns an array of all values in the `Map`. Example:

```text
map_values(json_decode('{"a": 1, "b": 2}')) = [1, 2]
```

<a id="mgetkey-string-array-map-map---any"></a>

### mget(Key: string | array, Map: map) -> any

Returns the value of the specified `Key` in the `Map`, or `undefined` if the `Key` does not exist in the `Map`. You can use an array to specify multiple keys at once to get associated values from a nested map. Example:

```text
mget('c', json_decode('{"a": {"b": 1}}')) = undefined
json_encode(mget('a', json_decode('{"a": {"b": 1}}'))) = '{"b": 1}'
mget(['a', 'b'], json_decode('{"a": {"b": 1}}')) = 1
```

<a id="mputkey-string-array-value-any-map-map---map"></a>

### mput(Key: string | array, Value: any, Map: map) -> map

Insert the `Key` and associated `Value` into the `Map` and return the updated map. If the `Key` already exists in the original `Map`, the old associated value will be replaced with the new value. You can use an array to specify multiple keys at once to insert data into a nested map. Example:

```text
mget(['a', 'b'], mput(['a', 'b'], 2, json_decode('{"a": {"b": 1}}'))) = 2
mget(['a', 'b'], mput(['a', 'b'], 2, json_decode('{"c": 1}'))) = 2
```

<a id="map_sizemap-map---any"></a>

### map_size(Map: map) -> any

Returns the size of the keys in a `Map`. Example:

```text
map_size(json_decode('{}')) = 0
map_size(json_decode('{"msg": "hello"}')) = 1
```

## Array Operation Functions

<a id="containsitem-any-array-array---boolean"></a>

### contains(Item: any, Array: array) -> boolean

Determine whether the array `Array` contains the specified `Item`. Example:

```text
contains(2, [1, 2, 3]) = true
contains(2.3, [1.8, 2.5, 2.0]) = false
contains('John', ['John', 'David']) = true
contains([1, 2], [a, b, [1, 2]]) = true
contains(json_decode('{"a": 1}'), [json_decode('{"a": 1}'), json_decode('{"b": 2}')]) = true
```

<a id="firstarray-array---any"></a>

### first(Array: array) -> any

Returns the first element in the array `Array`. `Array` cannot be empty. Example:

```text
# Correct
first(['John', 'David']) = 'John'

# Wrong
first([])
```

<a id="lastarray-array---any"></a>

### last(Array: array) -> any

Returns the last element in the array `Array`. `Array` cannot be empty. Example:

```text
# Correct
last(['John', 'David']) = 'David'

# Wrong
last([])
```

<a id="lengtharray-array---integer"></a>

### length(Array: array) -> integer

Returns the length of the array `Array`, that is, the number of elements in the `Array`. Example:

```text
length([1,2,3,4]) = 4
length([]) = 0
```

<a id="nthn-integer-array-array---any"></a>

### nth(N: integer, Array: array) -> any

Returns the Nth element in `Array`. `N` should not be larger than the length of `Array`. Example:

```text
# Correct
nth(1, [1,2,3]) = 1

# Wrong
nth(0, [1,2,3])
nth(4, [1,2,3])
```

<a id="sublistlength-integer-array-array---any"></a>

### sublist(Length: integer, Array: array) -> any

Returns a subarray starting from the 1st element in the array `Array` and having a maximum length of `Length`. If `Length` is greater than the length of `Array`, the entire array will be returned. Example:

```text
sublist(3, [1,2,3,4]) = [1,2,3]
sublist(10, [1,2,3,4]) = [1,2,3,4]
```

<a id="subliststart-integer-length-integer-arrayarray---any"></a>

### sublist(Start: integer, Length: integer, Array:array) -> any

Same as `sublist/2`, but you can use `Start` to specify which element to start returning from. If the requested range extends beyond the end of `Array`, the result contains the remaining elements from `Start` to the end. Example:

```text
sublist(2, 10, [1,2,3,4]) = [2,3,4]
```

## Hashing Functions

<a id="md5string-string---string"></a>

### md5(String: string) -> string

Computes an MD5 hash value of a fixed length of 128 bits for a `String` of any length. The hash value will be returned as text consisting of 32 hexadecimal digits. The letters in the returned string are fixed to lowercase (a ~ f).

Example:

```text
md5('hello') = '5d41402abc4b2a76b9719d911017c592'
```

<a id="shastring-string---string"></a>

### sha(String: string) -> string

Computes a SHA hash value of a fixed length of 160 bits for a `String` of any length using the **SHA-1** algorithm. The hash value will be returned as text consisting of 40 hexadecimal digits. The letters in the returned string are fixed to lowercase (a ~ f).

Example:

```text
sha('hello') = 'aaf4c61ddcc5e8a2dabede0f3b482cd9aea9434d'
```

<a id="sha256string-string---string"></a>

### sha256(String: string) -> string

Computes a SHA hash value of a fixed length of 256 bits for a `String` of any length using the **SHA-2** algorithm. The hash value will be returned as text consisting of 64 hexadecimal digits. The letters in the returned string are fixed to lowercase (a ~ f).

Example:

```text
sha256('hello') = '2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824'
```

<a id="hash_to_rangevalue-string-min-integer-max-integer---integer"></a>

### hash_to_range(Value: string, Min: integer, Max: integer) -> integer

This function has been introduced since EMQX 6.2.3.

Uses SHA-256 to hash `Value`, and then maps the hash to an integer in the inclusive range `[Min, Max]`. `Min` must be less than or equal to `Max`.

This function is useful when you need a stable bucket or shard number from a message field, such as distributing devices across multiple rules or actions by a topic segment.

Example:

```text
hash_to_range('A_C001', 0, 3) = 0
hash_to_range(nth(2, tokens(topic, '/')), 0, 3)
```

<a id="map_to_rangevalue-integer-string-min-integer-max-integer---integer"></a>

### map_to_range(Value: integer | string, Min: integer, Max: integer) -> integer

This function has been introduced since EMQX 6.2.3.

Maps `Value` to an integer in the inclusive range `[Min, Max]`. `Min` must be less than or equal to `Max`.

If `Value` is an integer, the function maps it directly to the range. If `Value` is a non-empty string, the function converts its binary representation to an unsigned integer before mapping it.

Example:

```text
map_to_range(7, 0, 3) = 3
map_to_range('a', 0, 3) = 1
```

## Compression and Decompression Functions

Note: Binary data cannot be JSON encoded directly, you must call the `bin2hexstr` function to convert it into the corresponding string composed of hexadecimal digits.

<a id="gunzipdata-binary---binary-string"></a>

### gunzip(Data: binary) -> binary | string

To decompress `Data`, `Data` must contain a gz header and a checksum at the end. Example:

```text
gunzip(hexstr2bin('1F8B0800000000000013CB48CDC9C9070086A6103605000000')) = 'hello'
```

<a id="gzipdata-binary-string---binary"></a>

### gzip(Data: binary | string) -> binary

Use the DEFLATE algorithm to compress `Data`, and the returned compression result includes the gz header and the checksum at the tail. Example:

```text
bin2hexstr(gzip('hello')) = '1F8B0800000000000013CB48CDC9C9070086A6103605000000'
```

<a id="unzipdata-binary---binary-string"></a>

### unzip(Data: binary) -> binary | string

Decompress `Data`. `Data` should not contain the zlib header and the checksum at the tail. Example:

```text
unzip(hexstr2bin('CB48CDC9C90700')) = 'hello'
```

<a id="zipdata-binary-string---binary"></a>

### zip(Data: binary | string) -> binary

Use the DEFLATE algorithm to compress `Data`, and the returned compression result does not include the zlib header and the checksum at the tail. Example:

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="zip_compressdata-binary-string---binary"></a>

### zip_compress(Data: binary | string) -> binary

Use the DEFLATE algorithm to compress `Data`. The returned compression result contains the zlib header and the checksum at the tail. Example:

```text
bin2hexstr(zip_compress('hello')) = '789CCB48CDC9C90700062C0215'
```

<a id="zip_uncompressdata-binary---binary-string"></a>

### zip_uncompress(Data: binary) -> binary | string

To decompress `Data`, `Data` must contain a zlib header and a checksum at the end. Example:

```text
zip_uncompress(hexstr2bin('789CCB48CDC9C90700062C0215')) = 'hello'
```

<a id="lz4_compressdata-binary-string---binary"></a>

### lz4_compress(Data: binary | string) -> binary

This function has been introduced since EMQX 6.2.3.

Compresses `Data` using the LZ4 Frame format. Example:

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

<a id="lz4_uncompressdata-binary---binary-string"></a>

### lz4_uncompress(Data: binary) -> binary | string

This function has been introduced since EMQX 6.2.3.

Decompresses `Data` in the LZ4 Frame format. Example:

```text
lz4_uncompress(lz4_compress('hello')) = 'hello'
```

## Bit Operation Functions

<a id="bitandnum1-integer-num2-integer---integer"></a>

### bitand(Num1: integer, Num2: integer) -> integer

Returns the **bitwise AND** result of `Num1` and `Num2`. Both input and output are signed integers. Example:

```text
bitand(10, 8) = 8
bitand(-10, -8) = -16
```

<a id="bitnotnum-integer---integer"></a>

### bitnot(Num: integer) -> integer

Returns the **bitwise negation** result of `Num`. Both input and output are signed integers. Example:

```text
bitnot(10) = -11
bitnot(-12) = 11
```

<a id="bitslnum-integer-shift-integer---integer"></a>

### bitsl(Num: integer, Shift: integer) -> integer

Shift `Num` bitwise to the left by `Shift` bits, filling the right margin with 0. Example:

```text
bitsl(8, 2) = 32
bitsl(-8, 2) = -32
```

<a id="bitsrnum-integer-shift-integer---integer"></a>

### bitsr(Num: integer, Shift: integer) -> integer

Shift `Num` to the right by `Shift` bits, and fill the left blank with the sign bit (that is, 0 for positive numbers and 1 for negative numbers). Example:

```text
bitsr(8, 2) = 2
bitsr(8, 4) = 0
bitsr(-8, 2) = -2
bitsr(-8, 6) = -1
```

<a id="bitornum1-integer-num2-integer---integer"></a>

### bitor(Num1: integer, Num2: integer) -> integer

Returns the **bitwise OR** result of `Num1` and `Num2`. Example:

```text
bitor(10, 8) = 10
bitor(-10, -8) = -2
```

<a id="bitxornum1-integer-num2-integer---integer"></a>

### bitxor(Num1: integer, Num2: integer) -> integer

Returns the **bitwise XOR** result of `Num1` and `Num2`. Example:

```text
bitxor(10, 8) = 2
bitxor(-10, -8) = 14
```

## Bit Sequence Operation Functions

The rule engine provides functions for manipulating bit sequences. For example `subbits` is used to extract a sequence of bits and convert it to a specified data type.

::: tip Note

The `binary` type represents a byte sequence, each byte consists of 8 bits, so the number of bits in any binary must be an integer multiple of 8. The `bitstring` type represents a bit sequence, which can consist of any number of bits.

Put simply, while every `binary` is a `bitstring`, the reverse is not always true.

It's important to note that `bitstring`, when its length is not divisible by 8, is not directly serializable to external formats like JSON.

Typically, it serves as an intermediate value before being converted to an integer or other suitable types.

:::

<a id="bitsizebin-binary---integer"></a>

### bitsize(Bin: binary) -> integer

Returns the number of bits in the bit sequence `Bin`. Example:

```text
bitsize('abc') = 24
bitsize('你好') = 48
```

<a id="bytesziebin-binary---integer"></a>

### bytesize(Bin: binary) -> integer

Returns the number of bytes in the byte sequence `Bin`. Example:

```text
bytesize('abc') = 3
bytesize('你好') = 6
```

<a id="subbitsbin-binary-bitnum-integer---integer"></a>

### subbits(Bin: binary, BitNum: integer) -> integer

Starting from the starting position of the byte sequence `Bin`, obtain the bits of length `BitNum` and convert them into unsigned integers according to the big-endian sequence. This function is equivalent to `subbits(Bytes, 1, BitNum, 'integer', 'unsigned', 'big')`.

Example:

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

Starting from the position `Start` of the byte sequence `Bin` (the starting position is 1), obtain the bits with a length of `BitNum` and convert them into an unsigned integer according to the big-endian sequence. This function is equivalent to `subbits(Bytes, Start, BitNum, 'integer', 'unsigned', 'big')`.

Example:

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

Starting from position `Start` of the byte sequence `Bin` (the starting position is 1), obtain the bits of length `BitNum`, and in accordance with the requested byte order, `Endianness`, and sign attribute, `Signedness`, convert them into data of the specified type `OutputType`.

Possible values for `OutputType` are:

- bits: abbreviation of bitstring
- integer
- float

Possible values for `Signedness` are:

- signed
- unsigned

Possible values for `Endianness` are:

- big
- little

Note that when `OutputType` is `float`, the parameter `Signedness` does not take effect. When `OutputType` is `bits`, the parameters `Signedness` and `Endianness` do not take effect.

Example:

```text
# 40782 = 0x9F4E
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'unsigned', 'big') = 40782
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'signed', 'big') = -24754

# 20127 = 0x4E9F
subbits(hexstr2bin('9F4E58'), 1, 16, 'integer', 'unsigned', 'little') = 20127

subbits(hexstr2bin('9F4E58'), 1, 16, 'float', 'unsigned', 'big') = -0.00713348388671875
subbits(hexstr2bin('9F4E58'), 1, 16, 'float', 'signed', 'big') = -0.00713348388671875
```

## Encoding and Decoding Functions

<a id="base64_decodedata-string---bytes-string"></a>

### base64_decode(Data: string) -> bytes | string

Decode `Data` from base64 format. Example:

```text
base64_decode('aGVsbG8=') = 'hello'
bin2hexstr(base64_decode('y0jN')) = 'CB48CD'
```

<a id="base64_decodedata-string-option1-string---bytes-string"></a>

### base64_decode(Data: string, Option1: string, ...) -> bytes | string

::: tip Note

This function with optional parameters has been introduced since EMQX 6.0.2.

:::

Decode `Data` from base64 format with optional parameters to control decoding behavior.

**Options:**

- **`no_padding`**: Decode without expecting padding characters (`=`). This is useful when working with Base64 strings that omit padding.
- **`urlsafe`**: Decode input using the URL-safe Base64 variant (expecting `-` and `_` instead of `+` and `/`).

You can use these options individually or combine them. When combining options, their order does not affect the result.

**Examples:**

```sql
-- Decode URL-safe base64
SELECT base64_decode(payload, 'urlsafe') as decoded FROM "t/#"

-- Decode unpadded URL-safe base64
SELECT base64_decode(payload, 'urlsafe', 'no_padding') as decoded FROM "t/#"
```

<a id="base64_encodedata-binary-string---string"></a>

### base64_encode(Data: binary | string) -> string

Encode `Data` to base64 format. Example:

```text
base64_encode('hello') = 'aGVsbG8='
base64_encode(hexstr2bin('CB48CD')) = 'y0jN'
```

<a id="base64_encodedata-binary-string-option1-string---string"></a>

### base64_encode(Data: binary | string, Option1: string, ...) -> string

::: tip Note

This function with optional parameters has been introduced since EMQX 6.0.2.

:::

Encode `Data` to base64 format with optional parameters to control encoding behavior.

**Options:**

- **`no_padding`**: Encode without padding characters (`=`). This is useful when you need to remove padding from encoded strings.
- **`urlsafe`**: Use the URL-safe Base64 variant, which encodes data using `-` and `_` instead of `+` and `/`, so the result can be embedded in URLs without further escaping.

You can use these options individually or combine them. When combining options, their order does not affect the result.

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

Decode `Data` from JSON format. Example:

```text
map_get('a', json_decode('{"a": 1}')) = 1
```

<a id="json_encodedata-array-map---string"></a>

### json_encode(Data: array | map) -> string

Encode `Data` to JSON format. Example:

```text
json_encode([1,2,3]) = '[1,2,3]'
```

<a id="bin2hexstrdata-binary---string"></a>

### bin2hexstr(Data: binary) -> string

Convert binary data to the corresponding string of hexadecimal digits. Example:

```text
bin2hexstr(zip('hello')) = 'CB48CDC9C90700'
```

<a id="hexstr2bindata-string---binary"></a>

### hexstr2bin(Data: string) -> binary

Converts a string of hexadecimal digits to the corresponding binary data. Example:

```text
unzip(hexstr2bin('CB48CDC9C90700')) = 'hello'
```

<a id="sqlserver_bin2hexstrdata-binary-string---string"></a>

### sqlserver_bin2hexstr(Data: binary | string) -> string

Converts arbitrary binary data to a binary type in Microsoft SQL Server, that is, a HEX-encoded string with a `0x` prefix.

::: tip Note

This function can be used with the `CONVERT` function in Microsoft SQL Server to write UTF-16 little-endian encoded Unicode strings to SQL Server versions that do not support UTF-8 encoding.

:::

```
sqlserver_bin2hexstr('hello') = '0x68656C6C6F'
sqlserver_bin2hexstr(str_utf16_le('hello')) = '0x680065006C006C006F00'
sqlserver_bin2hexstr(str_utf16_le('你好')) = '0x604F7D59'
```

### Schema Registry Functions

Use `schema_encode` to encode a map as [Protobuf (Protocol Buffers)](https://developers.google.com/protocol-buffers) or [Avro](https://avro.apache.org/) binary data. Use `schema_decode` to decode that binary data into a map. Both functions use a schema registered in [Schema Registry](../data-quality/schema-registry.md).

<a id="schema_encodeschemaid-string-data-map---binary"></a>

### schema_encode(SchemaID: string, Data: map) -> binary

Encodes `Data` using the specified Avro Schema. Create a schema in the Schema Registry to get the ID.

<a id="schema_encodeschemaid-string-data-map-msgtype-string---binary"></a>

### schema_encode(SchemaID: string, Data: map, MsgType: string) -> binary

Encodes `Data` using the specified Protobuf Schema. Create a schema in the Schema Registry to get the ID. `MsgType` is used to specify the message type corresponding to `Data` in Protobuf Schema.

<a id="schema_decodeschemaid-string-bin-binary---map"></a>

### schema_decode(SchemaID: string, Bin: binary) -> map

Decodes `Bin` using the specified Avro Schema. Create a schema in the Schema Registry to get the ID.

<a id="schema_decodeschemaid-string-bin-binary-msgtype-string---map"></a>

### schema_decode(SchemaID: string, Bin: binary, MsgType: string) -> map

Decodes `Bin` using the specified Protobuf Schema. Create a schema in the Schema Registry to get the ID. `MsgType` is used to specify the message type corresponding to Data in Protobuf Schema.

### **Sparkplug B Functions**

EMQX also has special purpose functions for decoding and encoding Sparkplug B messages (`spb_decode` and `spb_encode`). You can read more about the sparkplug functions in [Sparkplug B](../data-quality/sparkplug.md).

## Date and Time Conversion Functions

<a id="date_to_unix_tsunit-string-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, FormatString: string, DateTimeString: string) -> integer

Parses the datetime string `DateTimeString` according to the format string `FormatString`, converting it to Unix time in specified time unit `Unit`.

`second`, `millisecond`, `microsecond` and `nanosecond` are available Units.

The placeholders that can be used in `FormatString` are as follows:

| Placeholder | Meaning | Value range |
| ----------- | ------- | ------------|
| `%Y` | Four-digit year | 0000 - 9999 |
| `%m` | Two-digit month | 01 - 12 |
| `%d` | Two-digit day of the month | 01 - 31 |
| `%H` | Two-digit hour in 24-hour format | 00 - 24 |
| `%M` | Two-digit minute | 00 - 59 |
| `%S` | Two-digit second | 00 - 59 |
| `%N` | Nanoseconds | 000000000 - 999999999 |
| `%6N` | Microseconds, the first six digits of nanoseconds | 000000 - 999999 |
| `%3N` | Milliseconds, the first three digits of nanoseconds | 000 - 999 |
| `%z` | Time zone offset in the format `±hhmm` | -1159 - +1159 |
| `%:z` | Time zone offset in the format `±hh:mm` | -11:59 - +11:59 |
| `%::z` | Time zone offset in the format `±hh:mm:ss` | -11:59:59 - +11:59:59 |

Example:

```text
date_to_unix_ts('second', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00+08:00') = 1708671600
```

<a id="date_to_unix_tsunit-string-offset-string-integer-formatstring-string-datetimestring-string---integer"></a>

### date_to_unix_ts(Unit: string, Offset: string | integer, FormatString: string, DateTimeString: string) -> integer

If the `DateTimeString` does not contain a time zone offset, you can use `Offset` to manually specify the offset, other behavior are the same as `date_to_unix_ts/3`. `Offset` can be a string or the number of seconds expressed directly as an integer.

When `Offset` is a string, the following format can be used:

- `Z` or `z`, representing UTC offset 00:00.
- `±hh[:mm][:ss]` or `±hh[mm][ss]`, positive or negative time offset from UTC.
- `local`, indicates the offset corresponding to the system's local time zone.

Example:

```text
date_to_unix_ts('second', '+08:00', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708671600
date_to_unix_ts('second', 'Z', '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 07:00:00') = 1708671600
date_to_unix_ts('second', 14400, '%Y-%m-%d %H:%M:%S%:z', '2024-02-23 15:00:00') = 1708686000
```

<a id="format_dateunit-string-offset-string-integer-formatstring-string-time-integer---string"></a>

### format_date(Unit: string, Offset: string | integer, FormatString: string, Time: Integer) -> string

Converts a Unix time to a datetime string in the specified format. `Unit` represents the time unit of the Unix time Time to be converted, `Offset` represents the time zone offset in the output date and time, and `FormatString` represents the output date and time format.

See `date_to_unix_ts/3, 4` for possible values of `Unit`, `Offset` and `FormatString`.

Example:

```text
format_date('millisecond', '+08:00', '%Y-%m-%d %H:%M:%S.%6N%z', 1708933353472) = '2024-02-26 15:42:33.472000+0800'
format_date('millisecond', '+08:00', '%Y-%m-%d %H:%M:%S.%6N%:z', 1708933353472) = '2024-02-26 15:42:33.472000+08:00'
format_date('millisecond', '+08:20:30', '%Y-%m-%d %H:%M:%S.%3N%::z', 1708933353472) = '2024-02-26 16:03:03.472+08:20:30'
format_date('millisecond', 'Z', '%Y-%m-%d %H:%M:%S.%3N%:z', 1708933353472) = '2024-02-26 07:42:33.472+00:00'
format_date('millisecond', 28800, '%Y-%m-%d %H:%M:%S.%3N%:z', 1708933353472) = '2024-02-26 15:42:33.472+08:00'
```

### now_rfc3339() -> string

Returns the current system time as an RFC3339 datetime string in seconds. Example:

```text
now_rfc3339() = '2024-02-23T10:26:20+08:00'
```

<a id="now_rfc3339unit-string---string"></a>

### now_rfc3339(Unit: string) -> string

Same as `now_rfc3339/0`, but you can use `Unit` to specify the time unit, supporting `second`, `millisecond`, `microsecond` and `nanosecond`. Example:

```text
now_rfc3339('microsecond') = '2024-02-23T10:26:38.009706+08:00'
```

### now_timestamp() -> integer

Returns the current system time as a Unix timestamp in seconds. Example:

```text
now_timestamp() = 1708913853
```

<a id="now_timestampunit-string---integer"></a>

### now_timestamp(Unit: string) -> integer

Same as `now_timestamp/0`, but you can use `Unit` to specify the time unit, supporting `second`, `millisecond`, `microsecond` and `nanosecond`. Example:

```text
now_timestamp('microsecond') = 1708913828814315
```

<a id="rfc3339_to_unix_tsdatetimestring-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string) -> integer

Converts an RFC3339-compliant datetime string to a Unix timestamp. `2024-02-23T15:56:30Z` is a typical RFC3339 date and time string, which represents UTC time on February 23, 2024, 15:56:30.

Example:

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30Z') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30+08:00') = 1708674990
```

<a id="rfc3339_to_unix_tsdatetimestring-string-unit-string---integer"></a>

### rfc3339_to_unix_ts(DateTimeString: string, Unit: string) -> integer

Same as `rfc3339_to_unix_ts/1`, but you can use `Unit` to specify the unit of returned Unix timestamp, supporting `second`, `millisecond`, `microsecond` and `nanosecond`. Example:

```text
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'second') = 1708703790
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'millisecond') = 1708703790870
rfc3339_to_unix_ts('2024-02-23T15:56:30.87Z', 'microsecond') = 1708703790870000
rfc3339_to_unix_ts('2024-02-23T15:56:30.535904509Z', 'nanosecond') = 1708703790535904509
```

<a id="timezone_to_offset_secondsoffset-string---integer"></a>

### timezone_to_offset_seconds(Offset: string) -> integer

Converts a time zone offset as a string to an integer in seconds. The following are supported time offset representations:

- `Z` or `z`, representing UTC offset 00:00.
- `±hh[:mm][:ss]` or `±hh[mm][ss]`, positive or negative time offset from UTC.
- `local`, indicates the offset corresponding to the system's local time zone.

Example:

```text
timezone_to_offset_seconds('Z') = 0
timezone_to_offset_seconds('+08:00') = 28800
timezone_to_offset_seconds('local') = 28800
```

<a id="unix_ts_to_rfc3339time-integer---string"></a>

### unix_ts_to_rfc3339(Time: integer) -> string

Converts a Unix timestamp in seconds to an RFC3339-compliant datetime string, using the system's local time zone. Example:

```text
unix_ts_to_rfc3339(1708671600) = '2024-02-23T15:00:00+08:00'
```

<a id="unix_ts_to_rfc3339time-integer-unit-string---string"></a>

### unix_ts_to_rfc3339(Time: integer, Unit: string) -> string

Same as `unix_ts_to_rfc3339/1`, but you can use `Unit` to specify the time unit, supporting `second`, `millisecond`, `microsecond` and `nanosecond`. Example:

```text
unix_ts_to_rfc3339(1708671600766, 'millisecond') = '2024-02-23T15:00:00.766+08:00'
```

### MongoDB Time Functions

<a id="mongo_date---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date() -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

Returns the current time as a MongoDB ISODate type or string. Only supported for use in MongoDB related actions and SQL tests, and only in SQL tests `mongo_date()` returns a string, such as `ISODate("2024-02-23T15:00:00.123Z")`. Returns other than strings from `mongo_date()` are not currently supported as input to other functions.

Example:

```text
mongo_date() = 'ISODate("2024-02-23T15:00:00.123Z")'
```

<a id="mongo_datetimestamp-integer---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

Converts the specified Unix timestamp in milliseconds to the MongoDB ISODate type or string. Other behaviors are the same as `mongo_date/0`.

Example:

```text
mongo_date(now_timestamp('millisecond')) = 'ISODate(2024-02-23T15:48:57.871Z)'
```

<a id="mongo_datetimestamp-integer-unit-string---mongodb-isodatehttpswwwmongodbcomdocsmanualreferencemethoddate-string"></a>

### mongo_date(Timestamp: integer, Unit: string) -> [MongoDB ISODate](https://www.mongodb.com/docs/manual/reference/method/Date/) | string

Converts the specified Unix timestamp to the MongoDB ISODate type or string. You can specify the unit of the input timestamp through `Unit`. Other behaviors are the same as `mongo_date/0`.

Possible values for `Unit` are:

- `second`
- `millisecond`
- `microsecond`
- `nanosecond`

Example:

```text
mongo_date(now_timestamp('microsecond'), 'microsecond') = 'ISODate(2024-02-23T15:51:01.232Z)'
```

## UUID Functions

### uuid_v4() -> string

Generates a version 4 UUID. Example:

```text
uuid_v4() = 'f5bb7bea-a371-4df7-aa30-479add04632b'
```

### uuid_v4_no_hyphen() -> string

Generates a version 4 UUID without hyphens. Example:

```text
uuid_v4_no_hyphen() = 'f5bb7beaa3714df7aa3047921d017c59'
```

## System Function

<a id="getenvname"></a>

### Getenv(Name)

Return the value of the environment variable `Name` with the following constraints:

- Prefix `EMQXVAR_` is added before reading from OS environment variables. For example, `getenv('FOO_BAR')` is to read `EMQXVAR_FOO_BAR`.
- Values are immutable once loaded from the OS environment.

## Conditional Functions

<a id="coalescevalue1-any-value2-any---any"></a>

### coalesce(Value1: any, Value2: any) -> any

Returns `Value1` if it is non-null, or `Value2` otherwise. To check more than two values, pass a single array to `coalesce(Values: array) -> any`. It returns the first non-null element, or null if the array is empty or contains only nulls. For example, use `coalesce([payload.value, payload.fallback, 0])`.
This is useful in cases where you want to check if a data field is null and replace it with a default value.

For example, `coalesce(payload.value, 0)` returns `payload.value` if it is not null, or `0` if it is null.
It's equivalent to SQL expression `CASE WHEN is_null(payload.value) THEN 0 ELSE payload.value END`, but more concise.

::: tip Note

In EMQX rule SQL, a null-value's string form is by default `'undefined'`.

:::

<a id="coalesce_nevalue1-any-value2-any---any"></a>

### coalesce_ne(Value1: any, Value2: any) -> any

Similar to `coalesce`, but returns `Value2` if `Value1` is null or empty string.

::: tip Note

In EMQX rule SQL, a null-value's string form is by default `'undefined'`.

:::
