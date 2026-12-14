# Pointers

You have found the health, and it is on your scratch list. Then you quit the program
and start it again, and the list shows a `?`. Everything you found is gone.

In this chapter you learn why, and find the health in a way that lasts.

## Why things move

When a program needs room for something, such as a hero, it asks the system for some
memory. It gets whatever happens to be free at the time. Next time, something else
is free. It is like getting a table at a restaurant: you get one each time, but not
the same one.

But the program has to find its own hero somehow. It does what you would do and
writes it down: "the hero is at table 14". A number in memory that says where
something else is, is called a _pointer_.

And where is that note? Usually the first one is in a place that doesn't move: in
the program itself. A program is a file, and when it is started that file is put
into memory. Its parts always lie in the same order, at the same distance from its
beginning.

Each such file in memory is called a _module_. A program has one of its own and one
for each library it uses. In ptscan, a place inside a module is written with its
name:

```text
"pointers" + 0x3058
```

This means: find where the module `pointers` begins, and go `0x3058` bytes further
on. The beginning may move, but ptscan can always look that up.

So the plan is to start from a place that doesn't move, and follow the notes from
there.

## A program with pointers

The practice program in Python has far too much going on inside it for this. Here is
a small one in C, with a game that points to a player, who has the health. Save it
as `pointers.c`:

```c
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

struct player {
    char name[16];
    int health;
    int gold;
};

struct game {
    int level;
    struct player *player;
};

struct game *game;

int main(void) {
    srand((unsigned)time(NULL));

    game = malloc(sizeof(struct game));
    game->level = 1;

    /* Real programs never do things in quite the same order twice. */
    void *other = malloc(rand() % 3000);

    game->player = malloc(sizeof(struct player));
    *game->player = (struct player){"Rincewind", 1000, 250};

    for (;;) {
        printf("Level %d, health %d, gold %d\n", game->level,
               game->player->health, game->player->gold);
        printf("f to fight, q to quit: ");
        fflush(stdout);

        int key = getchar();

        if (key == 'q' || key == EOF) {
            free(other);
            return 0;
        }

        if (key == 'f') {
            game->player->health -= 7;
            game->player->gold += 3;
        }

        while (key != '\n' && key != EOF) {
            key = getchar();
        }
    }
}
```

You need a C compiler for it. On Linux this is usually a package called `gcc`. Build
the program and start it:

```sh
cc -o pointers pointers.c
./pointers
```

On Windows, install the C++ build tools of Visual Studio, open the **Developer
Command Prompt**, and build it with `cl pointers.c`. The program is then called
`pointers.exe`. What you see below is from Linux, so your paths will look a little
different.

```text
Level 1, health 1000, gold 250
f to fight, q to quit:
```

It lays things out in a different way each time it is started, like real programs
do.

## Finding it the usual way

This part you know. Attach to `pointers` and scan:

```text
value == 1000
```

```text
#    Pointer      Type   Last   Current
0    0xF4AD530    u32    1000   1000
```

Click the result and press **Add**, so that it is on the scratch list. If you have
more than one, fight and rescan first, like before.

This is the address the health has _today_.

## The pointer scan

Now for the other direction. You know where the health is, and you want to know
which notes lead there. A _pointer scan_ finds them. It looks for pointers to the
health, then for pointers to those, and so on, until it reaches a module.

It can easily find too much, so tell it not to go far:

1. In the **Pointer scan** part, press **Pointer scan settings** and set **Depth**
   to 2. This is about how many pointers in a row it may follow. Some paths come out
   a little longer.
2. Click the health on the scratch list.
3. Press the **Pointer scan** button at the top of the **Scratch** part.

In our case, it finds 28 ways to get to the health. Each is called a _path_. Here
are two of them:

```text
#    Path
0    "pointers" + 0x3058 -> 0x520
14   "pointers" + 0x3058 -> 0x8 -> 0x10
```

## Reading a path

Take the second one. Read each arrow as "follow the pointer, then go this much
further":

```text
"pointers" + 0x3058 -> 0x8 -> 0x10

1. Start at     "pointers" + 0x3058.    There is a pointer, to the game.
2. Follow it,   and go 0x8 further.     There is a pointer, to the player.
3. Follow it,   and go 0x10 further.    There is the health.
```

Or as a picture, with the addresses from this run:

```text
 the module             the game               the player

 "pointers" + 0x3058    0xF4AD010              0xF4AD520
 +-----------+          +-----------+          +-------------+
 | 0xF4AD010 | -------> | level     |    ----> | name        |
 +-----------+          +-----------+   |      |             |
                 + 0x8  | 0xF4AD520 | --       +-------------+
                        +-----------+   + 0x10 | health 1000 |
                                               +-------------+
```

You can see the same thing in the program. A `struct game` begins with the level,
and then has a pointer to the player. A `struct player` begins with 16 letters for
the name, and then has the health. And 16 is `0x10`.

So what is the first one, `-> 0x520`? It says that the health is `0x520` bytes after
the start of the game. Today that is true! But only because the player happened to
get a table that far from the game.

Both of them lead to the health right now, and ptscan can't know which of them means
something. But there is a way to find out.

## The test: start it again

Keep all of them. Click the first path, then hold Shift and click the last one, so
that all are selected. Then press **Add 28**. They are now on your scratch list,
below the plain address, and each one says 1000.

1. Quit the program with `q`. In ptscan, all the values turn into `?`, since there
   is nothing to read any more.
2. Press **Detach**, and start the program again.
3. Press **Refresh the list**, the button next to the process filter. ptscan
   remembers what you were looking at, and says **Session target pointers is
   running**, with the new process id. Press **Attach** there.
4. Scan once for `value == 1000`. Before the first scan, ptscan doesn't know where
   the modules are, and the paths show `?`.

Now look at the scratch list:

```text
Pointer                              Type   Address       Value
0xF4AD530                            u32    0xf4ad530     ?
"pointers" + 0x3058 -> 0x520         u32    0x1fe3f530    0
"pointers" + 0x3058 -> 0x8 -> 0x10   u32    0x1fe3fa60    1000
```

The plain address leads nowhere. The first path leads somewhere, but there is no
health there any more. And the last one found it, at a new address that you never
had to look for.

Fight once to be sure, and it follows along: 993.

In our case, 14 of the 28 paths were still right. The others are the ones that were
true by chance. Select those, and choose **More scratch actions** > **Remove**.

## Which one to keep

Of the 14 paths that still work, 13 begin in a library, such as `"libc.so.6"`. They
are real, but they take a detour through the library's own notes, and they may break
when the library is updated. The best path usually:

* **begins in the program itself**, here `"pointers"`,
* **is short**, as there is less that can change on the way,
* **survives many restarts**, and not just one. Real games need more than one test.
  Start a new level, load a saved game, and look again.

Keep a few, and not just one, until you know which of them last.

A path lasts as long as the program stays the same. When the game is updated, its
parts may move, and you have to do a new pointer scan.

## Changing a path by hand

Now that you can read a path, you can also write one. The player has gold too, right
after the health. The health takes four bytes, so the gold is 4 further on. That is
`0x14` instead of `0x10`.

Double-click the path that you kept. In **Pointer**, change the end of it, and press
**Save**:

```text
"pointers" + 0x3058 -> 0x8 -> 0x14
```

```text
Pointer                              Type   Address       Value
"pointers" + 0x3058 -> 0x8 -> 0x14   u32    0x1fe3fa64    253
```

There is the gold, and you didn't scan for it. One good path to a hero gives you
everything about the hero.

(Hex again: after `0x10`, which is 16, comes `0x11`, then `0x12`. So `0x14` is 20.)

## In a real game

It works the same, but there is more of everything. These are the settings you will
need:

* **Depth** is how many pointers in a row it follows. It starts at 7, and even our
  tiny program has 64,573 paths with that. Begin with 2 or 3, and add one at a time
  until you find paths that last.
* **Max offset** is how far it may go after each pointer. It starts at `0x1000`,
  which is enough for most things.
* **Max paths** is where it gives up. If you reach it, use a smaller depth.

ptscan forgets the paths when you attach to another process. Those you put on the
scratch list stay. If you have too many for that, choose **More path actions** >
**Save paths to file…**, and load them again later.

## What you have learned

* A program gets new memory each time it starts, so addresses change.
* A **module** is a file in memory, and distances inside it don't change.
* A **pointer path** begins in a module, and follows pointers from there.
* Many paths are right by chance. **Restart the program** to find out which ones.

The scratch list kept your paths through all of this. What else ptscan remembers is
in the [next chapter](sessions.md).
