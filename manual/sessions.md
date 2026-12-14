# Sessions and the scratch list

You quit ptscan for the day, and the next day you want to go on where you were. What
is still there? The short answer: **what you found is kept, and what you scanned is
not.** This chapter is the long one.

## The scratch list

The scratch list is for everything worth keeping. You have used it to hold on to the
health, and to test pointer paths. Here is the rest of what it can do.

Each entry is a pointer and a type. The pointer says where to look, and can be a
plain address or a path. The type says how to read what is there. The value is read
again every second. When there is nothing to read, it says `?`.

Double-click an entry, or select it and press **Edit**, to open it:

* **Pointer** is where it looks. Change it by hand as you did in the [last
  chapter](pointers.md#changing-a-path-by-hand).
* **Type** is how it reads it. If something is clearly not a `u32`, type `f32` here
  and see if it makes more sense. This is much quicker than a new scan.
* **Value** is for writing a new number to the program. Press **Write** to do it.

**Save** keeps the pointer and the type. **Write** changes the program. They have
nothing to do with each other.

Under **More scratch actions** you can also copy the entries, or remove those you
don't need.

Only keep plain addresses for as long as the program is running. The next day they
point at something else, or at nothing. What you want to keep for longer should be a
[pointer path](pointers.md).

### Sharing it

You can save the list to a file, with **More scratch actions** > **Save to file…**.
Give it to a friend with the same version of the same game, and they can use **Load
from file…** to get your paths without doing the work.

If there is something on the list already, ptscan asks whether to **Append** the new
entries to it or **Replace** it.

## Sessions

A _session_ is a workspace with a name. You have been in one all along. It is called
`Default`, and you can see its name at the top of the page.

As soon as you look at more than one program, it is nice to have one for each.
Otherwise the paths of one game end up among those of another. Try it:

1. Press the button with the session's name, **Default**. The **Sessions** window
   opens.
2. Type a name into **New session name**, such as `Practice`, and press **Create**.
3. It is in the list now, but not open yet. With it selected, press **Open**.

Everything is empty, as if you had just started. Attach to the practice program and
add something to the scratch list. Then open the `Default` session again, in the
same way. There are your pointer paths.

You can **Rename** and **Delete** sessions here too. The one that is open can't be
deleted, so open another one first.

### What is kept

There is no button to save a session. It is saved as you go, and the one that was
open last is opened again the next time you start ptscan.

| Kept | Forgotten |
|-|-|
| The scratch list: pointers and types | The values. They are read from the program |
| The filter you typed, and the scan options | The results of the scan |
| The settings of the pointer scan | The paths it found, unless you put them on the scratch list |
| The name of the program you were attached to | Being attached to it |
| How you arranged the page | |

Scan results are forgotten for a good reason. They are addresses, so they would be
wrong the next time the program starts anyway.

When you open another session, you are also detached from the program, and the scan
is dropped. So finish what you are doing, or put it on the scratch list first.

### Coming back

A session remembers its program by name. When you open it again, ptscan looks for it
and offers to attach:

```text
Session target pointers is running (452940)
```

Press **Attach**, scan once so that paths can find their way, and your values are
back. If it says that the program is not running, start it and press **Refresh the
list**. If there are several with the same name, as there often are with `python3`,
press **Show them** and pick the right one.

## Starting ptscan in other ways

Mostly you just start `ptscan`. There are a few options for when you need something
else:

| Option | What it does |
|-|-|
| `--no-browser` | Doesn't open your web browser. Open the page yourself at <http://127.0.0.1:7431>. |
| `--bind ADDR` | Uses another address than `127.0.0.1:7431`. |
| `--db PATH` | Keeps the sessions in another file. |
| `--no-tray` | Doesn't show the icon in the notification area on Windows. |

For example, this starts a second ptscan next to the first, with sessions of its
own:

```sh
ptscan --bind 127.0.0.1:7432 --db other.db
```

Keep the `127.0.0.1` part. With another address, others on your network may be able
to reach ptscan, and anyone who can reach it can read and change your programs.

Normally the sessions are in a file called `ptscan.db`. If you want a backup, stop
ptscan and copy it:

* Linux: `~/.local/share/ptscan/ptscan.db`
* Windows: `%LOCALAPPDATA%\ptscan\ptscan.db`

## What you have learned

* The scratch list keeps pointers and types, and reads the values as you watch.
* A session keeps the scratch list, your settings and the name of the program. It is
  saved by itself.
* Scan results are never kept.

That was the last of the lessons. If something doesn't work as it should, there is a
chapter about [troubleshooting](troubleshooting.md).
