# Your first scan

In this chapter you find a number inside a running program, watch it change, and
then change it yourself. It takes about ten minutes.

## A program to practise on

Practising on a real game is hard, since you don't know what is going on inside.
So here is a tiny one. It has a hero with some health, some energy and some gold.

It is written in Python. Most Linux systems have Python already. On Windows, get
it from [python.org](https://www.python.org/downloads/). Save this as
`practice.py`:

```python
import ctypes
import os
import random


class Player(ctypes.Structure):
    _fields_ = [
        ("health", ctypes.c_int32),
        ("energy", ctypes.c_float),
        ("gold", ctypes.c_double),
        ("name", ctypes.c_char * 16),
    ]


player = Player(1000, 80.0, 250.0, b"Rincewind")

print(f"Process id: {os.getpid()}")

while True:
    bar = "#" * round(player.energy / 5)
    print()
    print(f"Name:   {player.name.decode()}")
    print(f"Health: {player.health}")
    print(f"Energy: [{bar:<20}]")
    print(f"Gold:   {player.gold:.0f}")

    command = input("f to fight, r to rest, Enter to look, q to quit: ")

    if command == "f":
        player.health -= random.randint(5, 40)
        player.energy = max(player.energy - random.uniform(5, 15), 0)
        player.gold += random.randint(1, 20)
    elif command == "r":
        player.health += random.randint(5, 40)
        player.energy = min(player.energy + random.uniform(5, 15), 100)
    elif command == "q":
        break
```

You don't have to understand it. The `ctypes` part makes Python keep the numbers
the way most games do, rather than in its own peculiar way.

Open a terminal in the directory you saved it in and start it. On Windows, type
`python` instead of `python3`:

```text
> python3 practice.py
Process id: 101037

Name:   Rincewind
Health: 1000
Energy: [################    ]
Gold:   250
f to fight, r to rest, Enter to look, q to quit:
```

Type `f` and press Enter to fight, which costs health. Type `r` and press Enter
to rest, which gives some back. **Try it a little, then quit with `q` and start it
again**, so that health is back at 1000. Leave it running.

## Attaching

A running program is called a _process_. Each has a number, its _process id_ or
_PID_, and the practice program prints its own when it starts. Yours is different
from the one above.

[Start ptscan](installing.md#starting-it-for-the-first-time). It has four parts:

```text
+-----------+---------------------------+
|           |  Scan                     |
|           |                           |
| Processes +-------------+-------------+
|           |  Scratch    |  Pointer    |
|           |             |  scan       |
+-----------+-------------+-------------+
```

Many of the buttons are only an icon. Rest the mouse on one to see its name.

On the left are the processes on your computer. You have to tell ptscan which of
them to look into. This is called _attaching_.

1. Type the process id into **Filter by name or pid**. One process is left in the
   list, called something like `python3.15`. If there is none, press the refresh
   button next to the field: the list is from before you started the program.
2. Click the process, then **Attach**.

The top of the page now says **Attached to python3.15 (101037)**. The practice
program didn't notice a thing.

## The first scan

The hero has 1000 health. Somewhere in the memory of the process is the number
1000. You are going to ask ptscan for every place that holds it.

In the **Scan** part, type this into **Filter**, and press **Scan**:

```text
value == 1000
```

A _filter_ is a question that ptscan asks about every place in memory. `value` is
what is in that place, and `==` means "is equal to".

```text
Found 15 results in 1 ms
```

If it says **Scan failed** instead, see
[troubleshooting](troubleshooting.md#the-scan-fails).

There are 15 places that hold 1000. You may have a few more or less. In the list
below, each of them has a row:

```text
#    Pointer                             Type   Last   Current
0    0x7FC833E66388                      u32    1000   1000
1    0x7FC833E663D0                      u32    1000   1000
2    0x7FC833E7FAAC                      u32    1000   1000
     ...
10   "libpython3.15.so.1.0" + 0x6844E8   u32    1000   1000
```

**Pointer** says where the place is. Don't mind what it looks like for now, the
[next chapter](memory.md) is about that. **Last** is what was there when you
scanned, and **Current** is what is there now.

Only one of these is the health of your hero. The others are 1000 for reasons of
their own, and from here they all look the same. How do you tell them apart?

## Narrowing it down

You make the number change. The health will follow, and the others won't.

Go to the practice program, and fight once with `f`:

```text
Health: 963
```

Now look at the list in ptscan. **Current** is read again every second, so you can
see what happened:

```text
#    Pointer          Type   Last   Current
0    0x7FC833E66388   u32    1000   963
1    0x7FC833E663D0   u32    1000   963
2    0x7FC833E7FAAC   u32    1000   1000
```

With 15 rows you could pick them out by eye. With a million you can't, so let
ptscan do it. Change the filter to the health that you have now, and press the
button again. It is called **Rescan** this time:

```text
value == 963
```

```text
Found 2 results in 0 ms
```

A rescan does not look through all of memory. It only looks at the places you
already have, and keeps those that match. That is the whole trick: scan, make the
value change, scan again, until there are only a few left.

If you still have more than a handful, fight and rescan once more.

## Which one is it?

Here are two places left, and fighting more does not help. Both of them follow the
health each time. You may have just one, or three.

This is very common. A program often has more than one copy of a number: one that
counts, and others it made along the way, such as to print it. There is a simple
way to find out which is which. Change one, and see if the program cares.

Double-click the first row. A window opens, with a field called **Value**. Type
7777 there, and press **Write**:

```text
Now 7777
```

Go to the practice program and press Enter to look:

```text
Health: 963
```

Nothing happened. If you look in ptscan, the 7777 is gone as well. This was a
copy, and the program has written over it.

Press Escape to close the window, and do the same with the second row and 5000.
Then look again:

```text
Health: 5000
```

There it is! You have changed a number inside another program.

If you have only one row, then that is the one. Change it to 5000 in the same way.

## Keeping it

Close the window, and click the row that worked once. Then press **Add**, above the
list. The place is now in the **Scratch** part at the bottom:

```text
Pointer          Type   Address          Value
0x7FC833E663D0   u32    0x7fc833e663d0   5000
```

The scratch list is where you keep what you have found. It stays when you start
looking for something else, and **Value** is read again every second. Fight a
couple of times, and watch it go down.

You can change it from here too. Double-click the row, type a number into
**Value**, and press **Write**. Give the hero 1000 health back.

## What you have learned

* You **attach** to a process to look into it.
* A **scan** finds each place in memory that matches a filter.
* When the value has changed, a **rescan** keeps the places that still match.
* When some are left that all seem right, **write** to them to see which matters.
* The **scratch list** keeps what you have found.

The gold and the energy are still out there, and each of them needs one more idea.
The [next chapter](memory.md) has the one you need for the gold.
