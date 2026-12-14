# Troubleshooting

Find what you see in this list, and go from there.

* [ptscan doesn't start, or the page doesn't open](#ptscan-doesnt-start)
* [I can't find my program in the list](#the-program-isnt-in-the-list)
* ["Operation not permitted"](#operation-not-permitted)
* ["Scan failed"](#the-scan-fails)
* [The scan finds nothing](#no-matches)
* [The scan finds far too much](#too-many-matches)
* [My number changes back](#the-value-changes-back)
* [The scratch list shows `?`](#the-scratch-list-shows-a-question-mark)

## ptscan doesn't start

```text
Error: binding 127.0.0.1:7431

Caused by:
    Address already in use (os error 98)
```

It is running already. Open <http://127.0.0.1:7431> to get to it. If it is some
other program that uses that address, give ptscan [another
one](sessions.md#starting-ptscan-in-other-ways).

If ptscan starts but no page opens, open that same address in your browser.

## The program isn't in the list

The list shows what was running when you opened the page. Press the refresh button
next to the filter, and make sure that the filter is empty or matches the name.

The name isn't always what you expect. A Python program is called `python3.15` or
similar, and a game may be started by a launcher with another name. The number works
as well as the name.

## Operation not permitted

```text
Scan failed: failed to scan for thread exit: system error: Operation not permitted (os error 1)
```

This is Linux keeping ptscan out. You can see the program and even attach to it, but
when ptscan tries to read its memory, the system says no. The chapter about
installing shows [how to give it
permission](installing.md#permission-to-look-at-other-programs).

* Did it work before you restarted the computer? The setting you made may have
  lasted only until then.
* Did it work before you updated ptscan? If you used `setcap`, run that command
  again.
* Does the program belong to another user, or to the system? Then relaxing the rule
  isn't enough.

On Windows, a program that was started as administrator can only be opened by a
ptscan that was started as administrator.

## The scan fails

When a scan fails, the results you had are still there. Change the filter and try
again.

### "is not aligned to step"

```text
Scan failed: address 0x563BE6EDBA72 is not aligned to step 4
```

There is nothing wrong with your filter. This is a fault in ptscan that some numbers
run into, and others not. It only happens in a first scan that looks for an exact
number with `==`. There are two ways around it:

* Ask for a range instead, which means the same thing:

  ```text
  value >= 280 and value <= 280
  ```

* Or open **Scan options** and set **Alignment** to 1. Clear it again when you are
  done, since scans are slower and find more with it.

### "cannot determine type of value"

Two things cause this:

* You used `last` or `initial` in a first scan, where there is nothing earlier to
  compare with. Begin with something like `value is i32`, and use `value < last` in
  the rescan.
* There is a spelling mistake. A word that ptscan doesn't know is taken to be text,
  so `helth == 5` compares a text to a number.

### "failed to convert"

The number doesn't fit its type. A `u8` holds 255 at most, so `1000u8` fails. A
`u32` can't be negative, so write `-5i32` and not `-5`.

### "bad operation"

You used arithmetic on a number with decimals, which [doesn't
work](filters.md#a-little-arithmetic). Use a range.

## No matches

You typed the number that is on the screen, and nothing is found. Or something is,
but none of it follows when the number changes. Try these in order:

1. **Is it a first scan?** If the button says **Rescan**, you are only searching
   what you already have. Choose **More scan actions** > **Discard every scan**.
2. **Did the number change while you were typing?** Pause the game, or use a range.
3. **Is it another type?** This is the most common reason. Try `1000f32` and
   `1000f64`, then `1000u16`. There is more about it
   [here](memory.md#the-same-boxes-read-another-way).
4. **Is it rounded?** 250 on the screen may be 249.7 in memory. Ask for
   `value > 249f64 and value < 251f64`.
5. **Is it really the number you see?** A game may store 73% as 0.73, or count the
   damage you have taken instead of the health you have left. Don't ask for the
   number at all, and look for [what goes up and
   down](scanning.md#narrowing-without-a-number).
6. **Is "Modules only" on?** It is in **Scan options**, and leaves out most of the
   memory.

ptscan only scans memory that the program can write to, since what can't be written
to can't change. It also leaves out the _stacks_, where a program keeps short-lived
notes for what it is doing at the moment.

## Too many matches

That is normal, and more scans are the cure:

* Change the number and rescan. Twice is often enough, if it is an odd number.
* Let it stand still for a while and use `value == last`. This removes what moves on
  its own.
* Begin with a better question. `value > 1f32 and value <= 100f32` finds far less
  than `value > 0f32`.
* Ask about [the neighbours](filters.md#looking-next-door) as well, if you know any
  of them.

If a few are left that always change together, they are copies. Write to one at a
time and see which of them [the program cares about](first-scan.md#which-one-is-it).

## The value changes back

You write a number, and a moment later the old one is back. You have found a copy,
and the program writes over it again and again. Go back to the list and try the
other places.

If there are no others, look for the real one as [another
type](memory.md#the-same-boxes-read-another-way). A game may count health with
decimals, and only make a whole number of it for the screen. Then you have found the
one for the screen.

If the number stays, but nothing happens in the game, do something that makes the
game look at it again, such as losing a little health.

In an online game, the number that counts is on somebody else's computer. You can't
change it from yours, and you shouldn't try.

## The scratch list shows a question mark

A `?` means that there was nothing to read there.

* **Every entry shows it.** The program has stopped, or you aren't attached. Press
  **Detach**, then [attach again](sessions.md#coming-back). The top of the page may
  still say that you are attached after the program has stopped.
* **The paths show it right after attaching.** Run a scan, any scan. ptscan doesn't
  know where the modules are before the first one.
* **A plain address shows it.** It is from an earlier run of the program. You need a
  [pointer path](pointers.md).
* **A path shows it after a scan.** It doesn't lead anywhere right now. Perhaps
  there is no hero before you have loaded a game. If it stays that way, the path was
  right by chance, or the game has been updated.
