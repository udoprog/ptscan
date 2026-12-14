# Narrowing down

So far you have always known the number you were looking for. Often you don't. A
game shows a health bar without a number, and nobody tells you how fast you are
running.

You can still find it, because you know something else: when it goes up, and when it
goes down. That turns out to be enough.

## Scans and rescans

First, what you did in the last two chapters, a little more carefully.

The **first scan** goes through the memory of the program and keeps each place that
matches. It also settles the type. If you start with `250f64`, everything you have
from then on is an `f64`.

A **rescan** only looks at the places you have, and keeps those that still match.
The list can only get shorter. If what you want isn't in the first scan, no rescan
will bring it back.

This gives you a simple rule: **start wide enough to be sure, then narrow down.** It
doesn't matter much if the first scan finds a million places.

The button says **Scan** when you are about to do a first scan, and **Rescan** after
that. To start over, press **More scan actions** and choose **Discard every scan**.

## Narrowing without a number

You are going to find the energy of the hero. This is all you can see of it:

```text
Energy: [##########          ]
```

What do you know? It has decimals, perhaps, since most bars do. It is not empty, so
it is more than 0. And there is a full bar somewhere, and it would be natural if
that was 100.

Discard what you have, and start with just that:

```text
value > 1f32 and value <= 100f32
```

```text
Found 1159 results in 0 ms
```

That is every `f32` that is more than 1 and at most 100. The energy should be one of
them. Now make it change. Fight once:

```text
Energy: [#########           ]
```

It went down. You don't know by how much, and you don't have to. Rescan with this:

```text
value < last
```

`last` is what was in the same place at the previous scan. So this keeps the places
where the number is less than it was, whatever it was:

```text
Found 3 results in 0 ms
```

From 1159 to 3 in one go! Nearly everything in a program stands still, and this
keeps only what moved, in the right direction. Now go the other way. Rest with `r`,
and the bar grows to twelve marks:

```text
value > last
```

```text
#    Pointer          Type   Last        Current
0    0x7F2A86D6A3D4   f32    58.118404   58.118404
1    0x7F2A86D6A464   f32    3.2040498   3.2040498
```

Two left, and only one of them makes sense. The whole bar has 20 marks. If that is
100, each mark is 5, and twelve marks are about 60. The first row it is.

Write 100 to it, then press Enter in the practice program to look:

```text
Energy: [####################]
```

You have found a number that you never saw.

Your own numbers will be different, and you may need a few more rounds. Keep going
up and down until there is nothing left to remove.

## Standing still counts too

Each time you rescan, you tell ptscan something that you know. You also know
something when nothing happens.

Press Enter in the practice program a few times, without fighting or resting. The
energy doesn't change, so:

```text
value == last
```

This removes everything that moves on its own: clocks, counters, positions on the
screen. In a real game there are many of them, and they are hard to get rid of in
any other way.

Here are the ones you need the most:

| Filter | Keeps what |
|-|-|
| `value < last` | went down |
| `value > last` | went up |
| `value == last` | stayed the same |
| `value != last` | changed, either way |
| `value == initial` | is back to what it was at the first scan |

Note that `last` moves along. After each rescan, it is what the place held at _that_
scan. `initial` doesn't move, and is always the number from the first one.

All of these compare with an earlier scan, so they only work in a rescan. You can't
start with them.

## A good first question

You started at 1. Why not at 0? Because of this:

```text
value > 0f32 and value <= 100f32
```

```text
Found 321539 results in 2 ms
```

That is nearly 300 times as many. Look at what they are:

```text
#    Pointer          Type   Last
0    0x563BE6EA6008   f32    0.000000000000000000000000000000000000000000046
```

You saw this in the [last chapter](memory.md#the-same-boxes-read-another-way). It
isn't a number with decimals at all. It is something else, read the wrong way. Most
whole numbers come out as something tiny when you read them as `f32`. By starting at
1, you leave them all out.

You would have got there anyway: in our case, fighting left 28 of them, and resting
9. But if you know more, say it. "Between 1 and 100" is as easy to write as "more
than 0".

The same works for whole numbers. If the health is around 900 and you aren't sure
how the program rounds it:

```text
value >= 800 and value <= 1000
```

## When you went too far

You rested, but typed `value < last` by mistake. Now the energy is gone from the
list.

Press **Undo**, above the filter. It takes back the last scan and gives you the list
you had before it. You can press it several times, and **Redo** goes the other way.

This makes it cheap to guess. Not sure if the number went up or stayed the same? Try
one, see what is left, and undo if it looks wrong.

There is a limit. When a list is very large, about 100 MB, ptscan doesn't keep a
copy of it, and that scan can't be undone.

## When things move too fast

In the practice program, nothing happens until you press a key. A real game keeps
going while you are busy in ptscan, and the number may have changed again before you
press **Rescan**.

* **Pause the game**, if it can be paused. This is the best way by far.
* If it can't, use **Scan options** > **Suspend while scanning**. ptscan then stops
  the program for as long as the scan takes, so that nothing changes halfway
  through.
* Use filters that don't need the exact number. `value < last` works when you are
  too slow for `value == 973`.

## What you have learned

* Start wide, then narrow down. A rescan never adds anything.
* `last` is the number from the previous scan. With it you can look for what went
  up, what went down and what stayed the same.
* Standing still is also something you know.
* If a scan removed too much, **undo** it.

You have now written a few filters by just copying them. The [next
chapter](filters.md) is about writing your own.
