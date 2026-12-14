# Filters

A filter is a question with the answer yes or no. ptscan asks it about every place
in memory, and keeps those where the answer is yes.

You can do a lot with `value == 1000` and `value < last`. But the better the
question, the fewer wrong answers you get. At the end of this chapter you ask one
that finds the health of your hero in a single scan.

Start the practice program afresh and attach to it, so that you can try things along
the way. For a new first scan, remember to press **More scan actions** > **Discard
every scan**.

## The shape of a question

Most filters compare two things, one on each side of a sign:

```text
value  ==  1000
```

| Sign | Is the left side |
|-|-|
| `==` | equal to the right side? |
| `!=` | anything else than the right side? |
| `<` and `<=` | less? Or less or equal? |
| `>` and `>=` | greater? Or greater or equal? |

Note that "equal" is two signs. With one, ptscan tells you where it got lost:

```text
unexpected character `=` at position 6
```

What you compare can be:

* `value`: what is in the place right now.
* `last`: what was there at the previous scan.
* `initial`: what was there at the first scan.
* A number: `1000`, `-5i32`, `2.5`, or in hex, `0x3E8`.
* Text in quotes: `"Rincewind"`.

## Saying the type

You have seen that a number can be followed by its type, as in `250f64`. Without
one, a whole number is a `u32` and a number with decimals is an `f32`.

A `u32` can't be negative. So to look for a negative number, you have to say the
type:

```text
value == -5i32
```

The type has to fit the number. `1000u8` is an error, since a `u8` holds 255 at
most.

You only need this in the first scan. After that ptscan knows the type of each
place, and numbers without a type are taken to be the same as it. If you started
with `value == 250f64`, you can go on with `value == 269`.

You can also ask for the type and nothing else:

```text
value is i32
```

This keeps _everything_, so there will be a million or more. It is a good start when
you know nothing at all about the number, and it makes the next question
`value < last` or `value > last`.

## More than one question

Put `and` between two questions, and both have to be true:

```text
value >= 800 and value <= 1000
```

With `or`, one of them is enough. Say that the health was 924 and you were hit while
you were typing, so it might be 908 by now:

```text
value == 924 or value == 908
```

When you mix them, `and` goes first. Use parentheses to say what you mean:

```text
(value == 924 or value == 908) and value < last
```

## A little arithmetic

You can calculate with `+`, `-`, `*` and `/`. This is at its best together with
`last`.

Say that a game tells you "you lose 16 health!", but not how much you have left.
Then you know exactly one thing:

```text
last - value == 16
```

That is much sharper than `value < last`. In a real game a thousand numbers may go
down between two scans. Few of them go down by 16.

Two things to watch out for:

* **Put spaces around the minus.** `value - 1` is a subtraction, but `value -1` is
  an error.
* **Arithmetic only works with whole numbers.** For an `f32` or an `f64` the scan
  fails with "bad operation". Use a range there instead, such as
  `value > 280.5 and value < 281.5`.

## Text

Text works like numbers do. This finds the name of the hero:

```text
value == "Rincewind"
```

```text
#    Pointer          Type           Last          Current
0    0x7F2A86BAA498   string/UTF-8   "Rincewind"   "Rincewind"
1    0x7F2A86D6A3E0   string/UTF-8   "Rincewind"   "Rincewind"
2    0x7F2A86DAED80   string/UTF-8   "Rincewind"   "Rincewind"
```

The whole text has to match. If you only know how it starts, use `^`:

```text
value ^ "Rince"
```

ptscan can find text and show it, but it can't write it. Only numbers can be
changed.

### Patterns

Sometimes you know what a text looks like, but not what it says. For that there are
_regular expressions_, a way to write patterns that is used in many programs. The
sign for it is `~`:

```text
value ~ "Rince[a-z]+"
```

`[a-z]` is any one small letter, and the `+` after it means one or more of them. So
this is "Rince" and then some letters. Here are a few pieces that get you far:

| Pattern | Matches |
|-|-|
| `.` | Any character |
| `[0-9]` | Any digit |
| `[A-Z]` | Any capital letter |
| `a+` | One or more `a` |
| `a*` | Any number of `a`, or none |
| `^` | The start of the text, when it comes first |
| `$` | The end of the text, when it comes last |

A pattern may match anywhere in a text. With `^` and `$` you pin it to both ends.
This finds each text that is a capital letter, then small letters, and ends in
"wind", with nothing around it:

```text
value ~ "^[A-Z][a-z]+wind$"
```

To keep what does _not_ match a pattern, write `!~` instead of `~`.

## Looking next door

So far each question was about one place. You can also ask about the places around
it, and this is where filters become really sharp.

In the chapter about [memory](memory.md#neighbours), you saw that the hero is kept
together:

```text
+ 0    health    i32
+ 4    energy    f32
+ 8    gold      f64
+ 16   name      text
```

So the health is not just any 1000. It is the 1000 that has 250 gold 8 bytes further
on. And that is something you can ask for. Two new signs are needed:

* `&value` is the _address_ of the place. Read `&` as "where is".
* `*` does the opposite. It goes to an address and gets what is there. Read it as
  "what is at".

With these, you can go for a walk from the place you are in:

```text
&value                      where is this?
&value + 8                  and 8 bytes further on?
*(&value + 8)               what is there?
*(&value + 8) as f64        what is there, read as an f64?
```

Each place knows its own type, but nobody knows the type of what is next door. That
is why you say `as f64`, which means "read it as this type".

Put it all together, on a program that you just started:

```text
value == 1000 and *(&value + 8) as f64 == 250
```

```text
Found 1 results in 0 ms
```

One scan, one result, and it is the right one. No fighting, no narrowing. The 14
others hold 1000 too, but none of them has 250 gold beside it.

You can walk backwards as well. This starts at the name, and checks that the health
is 16 bytes before it:

```text
value == "Rincewind" and *(&value - 16) as i32 == 1000
```

Once you know how things lie in a program, a filter like this finds them again each
time you start it. Write it down somewhere, or keep it in a [session](sessions.md).

## Numbers that are addresses

Programs also keep addresses in memory, as a note of where something else is. Such a
number is called a _pointer_, since it points at something. In a filter, `*value`
follows it:

```text
*value == 1000
```

This doesn't look for 1000. It looks for places that _point at_ 1000:

```text
#   Pointer          Type      Last             Current
0   0x7F2A94D3E5C0   pointer   0x7F2A86D6A3D0   0x7F2A86D6A3D0
```

And there, in the last two columns, is the address of the health. Yours may have
more rows than this, since other places that hold 1000 can be pointed at too.

Pointers are what the [next chapter](pointers.md) is about, so it is fine if this is
still a bit hazy.

### When there is nothing there

A place may look like a pointer, yet point at nowhere. If you follow it, there is
nothing to read. ptscan calls this `none`.

It is not zero, and not an error. It is the lack of an answer. A comparison with
`none` is never true, so such places drop out by themselves, and mostly you don't
have to think about it.

If you want to ask for it, you can. This keeps the places where there is something
to read:

```text
value is pointer
```

and then, in a rescan:

```text
*value as i32 is not none
```

## Raw bytes

Finally, you can look for bytes exactly as they are in memory. Write them in hex,
between braces:

```text
value ^ {52 69 6e 63}
```

These are the letters "Rinc". You won't need this often. It is useful when you have
the bytes from some other tool, or when what you look for isn't a number or a text
at all.

## The Value field

Below **Filter** there is a field called **Value**. It is for showing something else
in the list than the value itself. Leave it empty. The filter can do everything in
this manual on its own.

## What you have learned

* Compare with `==`, `!=`, `<`, `<=`, `>` and `>=`, and combine with `and`, `or` and
  parentheses.
* `last - value == 16` finds what changed by an exact amount.
* `==` matches a whole text, `^` how it starts, and `~` a pattern.
* `&value` is where a place is, and `*` gets what is at an address. Together they
  let you ask about the neighbours.
* `none` means that there was nothing to read.

There is one thing left that filters can't give you: a place that stays found when
the program is started again. For that you need [pointers](pointers.md).
