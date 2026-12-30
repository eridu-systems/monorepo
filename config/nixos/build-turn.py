# build-turn QUEUE FREE SIZE [MIB [RANK]]: returns when a heavy build that takes so much memory (SIZE if it isn't said) may start. Says that it waits,
# and at the end for how long.
# They go one after the other, the lowest rank first (0 to 9, and 9 if it isn't said), then in the order they came. Each waits for the memory it needs
# beside what the last ones started will still take, and for threads, of which it needs the fewer the longer nothing has started.
# Who waits holds a lock on a file in QUEUE, so one that dies is passed over. QUEUE/starts has the time and the size of the last starts, for who holds its lock.
import fcntl
import os
import subprocess
import sys
import time

QUEUE, FREE, SIZE, *arguments = sys.argv[1:]
SIZE, RANK = map(int, [*arguments, *[SIZE, "9"][len(arguments) :]])
STARTS = os.path.join(QUEUE, "starts")
# what a build has taken and burdened so long after its start shows in the free memory and the load
SETTLED = 90
THREADS_EACH = 4


def enter():
    """The name of a new place in the queue. It is this process's until it ends."""
    name = f"{RANK}-{time.time_ns()}-{os.getpid()}"
    # others see it once it is locked
    hidden = os.path.join(QUEUE, "." + name)
    place = os.open(hidden, os.O_RDWR | os.O_CREAT, 0o644)
    fcntl.flock(place, fcntl.LOCK_EX)
    os.rename(hidden, os.path.join(QUEUE, name))
    return name


def leave(name):
    try:
        os.unlink(os.path.join(QUEUE, name))
    except FileNotFoundError:
        pass


def waits(name):
    """Whether the place is still someone's."""
    try:
        place = os.open(os.path.join(QUEUE, name), os.O_RDONLY)
    except FileNotFoundError:
        return False
    try:
        fcntl.flock(place, fcntl.LOCK_SH | fcntl.LOCK_NB)
        return False
    except BlockingIOError:
        return True
    finally:
        os.close(place)


def is_next(mine):
    for name in sorted(name for name in os.listdir(QUEUE) if name[0].isdigit() and name < mine):
        if waits(name):
            return False
        leave(name)
    return True


def lacking(now, starts):
    """What there isn't enough of, if anything."""
    free = int(subprocess.run([FREE], stdout=subprocess.PIPE, check=True).stdout) // 1024
    unsettled = [(1 - (now - start) / SETTLED, size) for start, size in starts]
    if free < SIZE + sum(part * size for part, size in unsettled):
        return f"memory, {free} MiB is free"
    load = os.getloadavg()[0] + sum(part * THREADS_EACH for part, _ in unsettled)
    since = now - max((start for start, _ in starts), default=0)
    if load > len(os.sched_getaffinity(0)) * (1.5 + since / SETTLED):
        return f"threads, the load is {load:.0f}"
    return None


def try_to_start(mine):
    """What it waits for, or None once it has started."""
    with open(STARTS, "r+") as file:
        fcntl.flock(file, fcntl.LOCK_EX)
        if not is_next(mine):
            return "the heavy builds before this one"
        now = time.time()
        starts = [(float(start), int(size)) for start, size in map(str.split, file) if 0 <= now - float(start) < SETTLED]
        lack = lacking(now, starts)
        if lack is None:
            file.seek(0)
            file.truncate()
            file.writelines(f"{start} {size}\n" for start, size in [*starts, (now, SIZE)])
            leave(mine)
        return lack


def say(text):
    print(f"build-turn: {text}", file=sys.stderr, flush=True)


arrived = time.monotonic()
mine = enter()
said = False
while lack := try_to_start(mine):
    if not said:
        say(f"waiting for {lack}")
        said = True
    time.sleep(1)
if said:
    say(f"waited {time.monotonic() - arrived:.0f} s")
