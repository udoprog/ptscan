# What memory looks like

You found the health by typing in the number you saw on the screen. Try that with
the gold, and you may well get nowhere. To see why, you have to know a little about
how a program keeps its numbers.

If you still have the practice program from the last chapter, quit it with `q` and
start it again, so that your numbers are close to the ones here. Then press the
refresh button next to the process filter in ptscan, and attach to the new one. It
has a new process id.

## A long street of boxes

Think of memory as a very long street of small boxes, side by side. Each box holds
one _byte_, which is a number from 0 to 255. Each has a house number as well, called
its _address_:

```text
address   ...  100   101   102   103   104   105  ...
             +-----+-----+-----+-----+-----+-----+
byte         |  72 | 105 |  33 |   0 | 232 |   3 |
             +-----+-----+-----+-----+-----+-----+
```

That is all there is. Your health, the name of the hero and the program itself are
all just bytes at some address.

Addresses are large, so they are written in _hexadecimal_, or hex. It counts with
sixteen digits instead of ten: after `9` come `A`, `B`, `C`, `D`, `E` and `F`, and
only then `10`. A number in hex starts with `0x`, so that you can tell. `0xA` is 10,
`0x10` is 16, and this is a typical address:

```text
0x7F2A86D6A3D0
```

You rarely have to convert one. It is enough to know that it is a number, and that
places with nearly the same address are close to each other.

## Numbers that don't fit in a box

A box holds 255 at most. So where does 1000 go? It takes several boxes next to each
other. The health of your hero takes four:

```text
address        ...D0   ...D1   ...D2   ...D3
             +-------+-------+-------+-------+
byte         |  232  |   3   |   0   |   0   |
             +-------+-------+-------+-------+
```

The second box counts 256s, like the second digit from the right counts tens when
you write a number. So this is 232 + 3 × 256, which is 1000.

The more boxes, the larger the number that fits. A programmer picks a size that is
large enough for whatever the number is for. And there are more choices than size.
Can it be negative? Can it have decimals? Together, the answers are called the
_type_ of the number.

| Type | Boxes | What it can hold |
|-|-|-|
| `u8` | 1 | 0 to 255 |
| `u16` | 2 | 0 to 65,535 |
| `u32` | 4 | 0 to about 4 billion |
| `u64` | 8 | 0 to a number with 20 digits |
| `i8`, `i16`, `i32`, `i64` | 1, 2, 4, 8 | The same sizes, when the number can be negative |
| `f32` | 4 | Numbers with decimals |
| `f64` | 8 | Numbers with decimals, more precisely |

There is a pattern to the names. `u` is for _unsigned_, which can't be negative. `i`
is for _integer_, a whole number that can. `f` is for _floating point_, which is how
computers write numbers with decimals. What follows is the size, counted in _bits_.
There are eight to a byte, so 32 bits are four boxes.

You have seen one of these already. When you scanned for 1000, the **Type** column
said `u32`. That is what ptscan looks for when you type a whole number and don't say
anything else.

## The same boxes, read another way

Here is the important part: **the boxes don't say what type they are.** There are
only bytes. The program knows what it put there, and nobody else does.

So the bytes have to be read as the same type that they were written as. These are
the four boxes of the health again, read in three ways:

```text
232, 3, 0, 0    as u32        1000
                as u8         232, and only the first box is used
                as f32        0.000000000000000000000000000000000000000001401
```

It works the same the other way around. 1000 as a `u32` and 1000 as an `f64` are the
same number to you, but in the boxes they look nothing like each other:

```text
1000 as u32     232   3   0   0
1000 as f64       0   0   0   0   0  64 143  64
```

Try it. To scan for another type, write it right after the number, without a space.
First the health, as a number with decimals:

```text
value == 1000f64
```

```text
Found 0 results in 4 ms
```

The hero has 1000 health, and ptscan finds nothing! It is not broken. There really
are no eight boxes in that program that look like 1000 written as an `f64`.

When a scan finds nothing, or finds places that don't follow the number, this is the
first thing to suspect. **Look for it as another type.**

## Finding the gold

Now it's clear what is different about the gold. The program shows it as a whole
number, 250, but you don't know that it _keeps_ it as one. Many games keep money,
health and time with decimals and round them off when they draw them on the screen.

Discard the old scan first. Press the **More scan actions** button at the top of the
**Scan** part, and choose **Discard every scan**. Otherwise you would search only
among the places you have. Then scan:

```text
value == 250f64
```

```text
Found 4 results in 4 ms
```

Fight once. In our case there is 269 gold now:

```text
#    Pointer          Type   Last   Current
0    0x7F2A86D68940   f64    250    250
1    0x7F2A86D69C00   f64    250    70.60880279541016
2    0x7F2A86D6A3D8   f64    250    269
3    0x7F2A94D17A20   f64    250    250
```

There is the gold, in the third row. Make sure by scanning for the new number, also
with `f64` after it. Double-click what is left and give yourself 9999 gold.

How would you have known to try `f64`? You wouldn't. You try the likely ones in
turn:

1. Whole numbers: nothing after the number, which means `u32`.
2. Decimals: `f32`, then `f64`. Games are fond of `f32`.
3. Small numbers, such as a level or a count of lives: `u8` or `u16`.

## Why there are so many matches

You asked for your health and got 15 places. By now you can see where they come
from.

**Some are the same number by chance.** A program has millions of boxes. If you look
for something common, you find it everywhere. Here is what four different scans
found in the practice program:

| Filter | Results |
|-|-|
| `value == 0` | 924,723 |
| `value == 80u8` | 8,176 |
| `value == 1000` | 15 |
| `value == 250f64` | 4 |

Zero is the most common of all, since memory that isn't used is full of it. Small
types match more often than large ones: one box being 80 is nothing special, but
eight boxes in a row being just right is.

**Some are copies.** The program took the number to print it, and what it left
behind is still there.

**Some are no longer anything.** Look at the second row of the gold above. It was
250, and is now 70.6. The program was done with that memory and used it for
something else.

So if you may choose, look for an odd number. Health of 973 is much better than 100,
and 100 is much better than 0.

## Neighbours

One last thing. Compare the addresses of the health and the gold, from the same run:

```text
health   0x7F2A86D6A3D0
gold     0x7F2A86D6A3D8
```

They are 8 apart. That is no accident. A programmer keeps things that belong
together in one place, and this is the hero, all of it:

```text
0x7F2A86D6A3D0   + 0    health    i32    1000
                 + 4    energy    f32    80
                 + 8    gold      f64    250
                 + 16   name      text   Rincewind
```

(The health is an `i32` here, though ptscan calls it a `u32`. For numbers that
aren't negative, the boxes of the two look exactly the same, so either will find
it.)

Your addresses are different, but the distances are the same. When you have found
one thing, the others are often right beside it. You will put that to good use in
the chapter about [filters](filters.md#looking-next-door).

## What you have learned

* Memory is a row of bytes, and each has an **address**.
* A **type** says how many bytes a number takes, and how to read them.
* Memory doesn't say what type it holds. If you can't find a number, try it as
  another type: `250f64`.
* Common numbers match everywhere, and odd ones hardly anywhere.
* Things that belong together are stored together.

There is still the energy. The program only shows a bar, so you don't even know the
number. That is what the [next chapter](scanning.md) is about.
