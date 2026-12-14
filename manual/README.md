# The ptscan manual

Welcome! **ptscan** lets you look inside a running program. It finds where the
program keeps a number, shows you that number as it changes, and lets you write
a new one in its place.

Say a game tells you that you have 1000 health. That number is stored somewhere
in your computer's memory, among many millions of others. You tell ptscan to
look for 1000, you lose a little health, you tell it what the number is now, and
soon there is only one place left that it could be:

```text
Pointer          Type   Last   Current
0x7FC833E663D0   u32    973    973
```

This manual assumes that you have never done anything like this. It introduces
one idea at a time, and you try each of them on a small practice program that
you run yourself. When you are done, you will be able to:

* find a number in a running program, even when you can't see what it is,
* watch it change, and change it yourself,
* write filters that say precisely what you are looking for,
* find the same value again after the program has been restarted.

Only use ptscan on programs of your own and on games you play by yourself.

## Getting started

1. [Installing ptscan](installing.md): getting it onto your computer, and giving
   it permission to look at other programs.
2. [Your first scan](first-scan.md): find a number, watch it, and change it.

## Understanding what you see

3. [What memory looks like](memory.md): addresses and types, and why you so often
   find more than you were looking for.
4. [Narrowing down](scanning.md): getting from a million matches to one, also when
   you don't know the number.
5. [Filters](filters.md): the small language you describe values in.

## Going further

6. [Pointers](pointers.md): why values move when a program is restarted, and how to
   find them anyway.
7. [Sessions and the scratch list](sessions.md): what ptscan remembers for you, and
   what it doesn't.
8. [Troubleshooting](troubleshooting.md): what to do when it doesn't work.
