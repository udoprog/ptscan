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

Saying it once is enough. In `value != 0 and value == 250f64`, both numbers are
taken to be `f64`. But a place is searched for as one type only, so
`value == 250f32 or value == 250f64` is an error. Do one scan for each instead.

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
* **Decimals are rarely exact.** `==` asks for exactly the same number, and an
  energy that looks like it went down by 10 may have gone down by 9.6. Ask for a
  range instead.

Arithmetic works on numbers with decimals too. After a first scan for
`value == 250f64`, fight once. If you won 13 gold, this finds it:

```text
value - last == 13
```

The energy bar doesn't say how much you lost, only that it shrank by a mark or
two, and a mark is about 5. Do the [first scan for the
energy](scanning.md#narrowing-without-a-number), fight, and ask for this:

```text
last - value > 5 and last - value < 15
```

In our case that took 1148 places down to one.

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

A pattern may match anywhere in a text, and the result is the whole text, from where
it starts. With `^` and `$` you pin the pattern to both ends. This finds each text
that is a capital letter, then small letters, and ends in "wind", with nothing
around it:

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
`none` is never true, unless it asks about `none` itself, so such places drop out
by themselves, and mostly you don't have to think about it.

If you want to ask for it, you can. Start by keeping the places that look like
pointers:

```text
value is pointer
```

and then, in a rescan, keep those where there is something to read:

```text
*value as i32 is not none
```

or those that point at nowhere:

```text
*value as i32 is none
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

Below **Filter** there is a field called **Value**. Usually you leave it empty, and
the list shows what is in each place. Write something there, like the left side of
a question, and the **Current** column shows what that comes to for each row. It
takes effect when you press **Scan** or **Rescan**, and is then read again every
second.

The filter still decides which places are kept. **Value** only changes what you are
shown about them. Try it on a practice program that you just started, with this in
**Value**:

```text
*(&value + 8) as f64
```

and `value == 1000` as the filter. Now each row shows what is 8 bytes further on:

```text
#    Pointer          Type   Last   Current
1    0x7F51F6666390   u32    1000   250
3    0x7F51F676587C   u32    1000   0
4    0x7F51F6765880   u32    1000   0
```

There is the hero, with 250 gold. The other rows show 0 or nonsense, as there is no
gold beside them. **Type** and **Last** are still about the place itself.

`last` and `initial` work here too. Change **Value** to this, press **Rescan**, and
then fight:

```text
last - value
```

Each row now shows how much it has gone down, without another scan. A row that
went up shows `none`, since a `u32` can't go below zero.

With pointers, **Value** can show what they point at. Discard the scan, and put
this in **Value** for a first scan with `*value == 1000`:

```text
*value as i32
```

Each row then shows 1000 under **Current**, next to the address it had under
**Last**. The `as i32` is needed, since nothing else says what is at the other end
of a pointer.

What you write here is only for looking. When you double-click a row, the window
offers to write the number that really is in that place, not the result of your
expression. ptscan remembers what is in **Value**, so empty it when you are done.

## What you have learned

* Compare with `==`, `!=`, `<`, `<=`, `>` and `>=`, and combine with `and`, `or` and
  parentheses.
* `last - value == 16` finds what changed by an exact amount. Use a range for
  numbers with decimals.
* `==` matches a whole text, `^` how it starts, and `~` a pattern.
* `&value` is where a place is, and `*` gets what is at an address. Together they
  let you ask about the neighbours.
* `none` means that there was nothing to read. `is none` and `is not none` ask
  about it.
* The **Value** field shows something else in the list, such as a neighbour.

There is one thing left that filters can't give you: a place that stays found when
the program is started again. For that you need [pointers](pointers.md).
