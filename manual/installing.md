# Installing ptscan

ptscan is a single program. It has no installer and needs nothing else to be
installed. It runs on Linux and Windows, on ordinary 64-bit PCs (`x86_64`).

* [On Linux](#on-linux)
* [On Windows](#on-windows)

## On Linux

Run this in a terminal:

```sh
curl -fsSL https://udoprog.github.io/ptscan/install.sh | sh
```

It downloads the latest release and puts `ptscan` in `~/.local/bin`. If that
directory is not on your `PATH`, the script tells you. Add it to your shell
profile, or start ptscan as `~/.local/bin/ptscan`.

To put it somewhere else, set `PTSCAN_INSTALL_DIR`:

```sh
curl -fsSL https://udoprog.github.io/ptscan/install.sh | PTSCAN_INSTALL_DIR=~/bin sh
```

There is one more thing to do before ptscan is useful on Linux.

### Permission to look at other programs

The memory of a running program holds everything it is working with. For a
password manager or a browser, that includes your secrets. So Linux has a rule
about which programs may look into the memory of others. Looking into another
program like this is called _tracing_ it, or _ptrace_ for short.

On many systems the rule is strict: a program may only trace the programs that it
started itself. Then, if something bad runs as you, it can't simply read the
passwords out of your browser. But it stops ptscan as well, since you start the
program you want to look at yourself.

See which rule your system has:

```sh
cat /proc/sys/kernel/yama/ptrace_scope
```

| It says | Who may look at a program |
|-|-|
| `0` | Any program that runs as the same user. ptscan works. |
| `1` | Only the program that started it. ptscan does not work yet. |
| `2` | Only programs with a special permission. ptscan does not work yet. |
| `3` | Nobody, and this can't be changed until you restart the computer. |

If it says `0`, or if there is no such file, you are done and can go on to
[starting ptscan](#starting-it-for-the-first-time). If it says `1` or `2`, you
have a choice to make.

**Relax the rule until the next restart.** This is a good way to try ptscan:

```sh
sudo sysctl kernel.yama.ptrace_scope=0
```

The cost is that while it is in effect, _every_ program you run can look into
your other programs, not only ptscan. When you restart the computer, the old rule
is back. To go back sooner, run the same command with the number you had before.

**Relax the rule for good.** Put the setting in a file, and it is applied every
time the computer starts:

```sh
echo 'kernel.yama.ptrace_scope = 0' | sudo tee /etc/sysctl.d/90-ptrace.conf
sudo sysctl --system
```

The cost is the same, but now it is permanent. Remove the file if you change your
mind.

**Give the permission to ptscan alone.** The rule stays as it is for everything
else, and ptscan gets an exception from it:

```sh
sudo setcap cap_sys_ptrace=ep ~/.local/bin/ptscan
```

This also works when the rule is `2`. The cost is that the exception is a large
one: anyone who can run this copy of ptscan can look into every program on the
computer, also those of other users and of the system. The exception belongs to
the file, so you have to give it again each time ptscan is updated.

If you are the only one using the computer and want to follow this manual, the
first choice is the one to start with.

## On Windows

1. Download the file ending in `windows.zip` from the
   [releases page](https://github.com/udoprog/ptscan/releases).
2. Open it and drag `ptscan.exe` to a folder of your own.
3. Double-click `ptscan.exe`.

You don't need to change any settings. If you later want to look at a program that
was started as administrator, ptscan has to be started as administrator too.

## Starting it for the first time

On Linux, type `ptscan` in a terminal. On Windows, double-click `ptscan.exe`.

Your web browser opens with ptscan in it. That may be unexpected, so here is how
it fits together: the ptscan you started does the work, and the page in your
browser is its window. Nothing is sent over the internet. ptscan listens at
`127.0.0.1`, an address that always means "this computer", and can't be reached
from others.

You should see a green **Connected** in the top left corner, and next to it **Not
attached**.

* Closing the page does not stop ptscan. Open <http://127.0.0.1:7431> to get it
  back.
* To stop ptscan, press Ctrl+C in the terminal it runs in.
  On Windows you can also right-click its icon in the notification area, next to
  the clock, and choose **Quit**.

## Updating

```sh
ptscan update
```

This replaces ptscan with the latest release, or tells you that you already have
it. Stop ptscan first and start it again afterwards, since a running ptscan stays
the version it was.

If you used `setcap` on Linux, run that command again now.

Next: [your first scan](first-scan.md).
