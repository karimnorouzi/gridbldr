"""Node connection graphs for pygridbldr.

Provides the per-node neighbour lists used by several GRID BUILDER
procedures:

- ``node_connections``       neighbours of every node (shared element /
                             shared segment)
- ``bandwidth``              current profile/bandwidth of the grid
- ``optimize_bandwidth``     reverse Cuthill--McKee renumbering
- ``write_connect_lst``      Edit/Node/Xtras -> "Save node connection
                             info to CONNECT.LST"

The original Fortran maintains an ``ncon``/``icon`` incidence list.  The
Python versions here recompute it on demand (there is no memory of the
data in the Grid object, so the graph is cheap to rebuild).

Node numbers are 1-based everywhere.
"""
from __future__ import annotations

import math
from typing import Dict, List, Sequence, Tuple

from .grid import Grid


# ======================================================================
# node connections
# ======================================================================
def node_connections(grid: Grid) -> List[List[int]]:
    """Return a list with one entry per node: sorted 1-based numbers of
    all distinct nodes connected to it by an element edge."""
    nn = grid.nn
    conn: List[set] = [set() for _ in range(nn)]
    for a, b, c in grid.in_:
        if a > nn or b > nn or c > nn:
            continue
        conn[a - 1].add(b)
        conn[a - 1].add(c)
        conn[b - 1].add(a)
        conn[b - 1].add(c)
        conn[c - 1].add(a)
        conn[c - 1].add(b)
    return [sorted(s) for s in conn]


def node_connection_counts(grid: Grid) -> List[int]:
    """Number of neighbours for each node."""
    return [len(c) for c in node_connections(grid)]


def connected_nodes(grid: Grid, node: int) -> List[int]:
    """Neighbours of ``node`` (1-based), sorted."""
    nn = grid.nn
    if not (1 <= node <= nn):
        return []
    out = set()
    for a, b, c in grid.in_:
        if a == node:
            out.add(b)
            out.add(c)
        elif b == node:
            out.add(a)
            out.add(c)
        elif c == node:
            out.add(a)
            out.add(b)
    return sorted(out)


# ======================================================================
# bandwidth
# ======================================================================
def bandwidth(grid: Grid) -> int:
    """Maximum difference between any two node numbers in an element."""
    b = 0
    for a, b1, c in grid.in_:
        b = max(b, abs(a - b1), abs(a - c), abs(b1 - c))
    return b


def average_bandwidth(grid: Grid) -> float:
    """Mean of the per-element max node-number difference."""
    if not grid.in_:
        return 0.0
    total = sum(max(abs(a - b), abs(a - c), abs(b - c))
                for a, b, c in grid.in_)
    return total / len(grid.in_)


def is_boundary_node(grid: Grid, node: int) -> bool:
    """True if the node lies on the outer or any area boundary."""
    on_set = set(grid.obn[1:])
    for bn in grid.bn:
        on_set |= set(bn[1:]) if bn and bn[0] == bn[-1] else set(bn)
    return node in on_set


# ======================================================================
# reverse Cuthill--McKee
# ======================================================================
def optimize_bandwidth(grid: Grid) -> List[int]:
    """Return a permutation that reduces the bandwidth.

    Implements the reverse Cuthill--McKee (RCM) algorithm on the node
    adjacency graph.  The returned list maps *old node number -> new
    node number*.  To apply it call :func:`apply_renumbering`.
    """
    nn = grid.nn
    if nn == 0:
        return []

    # Undirected graph: node i (0-based) -> set of neighbours
    adj = [set() for _ in range(nn)]
    for a, b, c in grid.in_:
        for u, v in ((a, b), (b, c), (c, a)):
            if 1 <= u <= nn and 1 <= v <= nn:
                adj[u - 1].add(v - 1)
                adj[v - 1].add(u - 1)

    degree = [len(s) for s in adj]
    perm = []                # old indices, in new order
    visited = [False] * nn

    def rcm(start: int):
        queue = [start]
        visited[start] = True
        head = 0
        while head < len(queue):
            v = queue[head]
            head += 1
            neigh = sorted(adj[v], key=lambda n: degree[n])
            for w in neigh:
                if not visited[w]:
                    visited[w] = True
                    queue.append(w)
        return queue

    # loop over components, starting from lowest-degree nodes
    starts = sorted(range(nn), key=lambda n: degree[n])
    for s in starts:
        if not visited[s]:
            queue = rcm(s)
            if len(queue) > 1:
                queue.reverse()          # reverse Cuthill-McKee
            perm.extend(queue)

    # new[v] = perm.index(v)
    new = [0] * nn
    for new_index, old in enumerate(perm):
        new[old] = new_index + 1         # 1-based new numbers
    return new


def apply_renumbering(grid: Grid, new_numbers: Sequence[int]) -> None:
    """Apply ``new_numbers[old-1] = new`` in place.

    Re-numbers every node reference in the element table and boundary
    lists.  Nodal coordinates and property arrays are permuted so that
    ``grid.x[new-1]`` is the coordinate of the node now numbered
    ``new``.
    """
    if len(new_numbers) != grid.nn:
        raise ValueError("renumbering length mismatch")
    old = list(range(1, grid.nn + 1))
    new2old = [0] * (grid.nn + 1)        # new -> old
    for old_node in old:
        new_node = int(new_numbers[old_node - 1])
        new2old[new_node] = old_node

    # permute node data
    x = [grid.x[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    y = [grid.y[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    flag = [grid.node_flag[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    bc1 = [grid.bc_1[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    bc2 = [grid.bc_2[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    bc3 = [grid.bc_3[new2old[n] - 1] for n in range(1, grid.nn + 1)]
    nprop = [grid.nprop[new2old[n] - 1] if n <= len(grid.nprop) else 0.0
             for n in range(1, grid.nn + 1)] if grid.nprop else []
    grid.x, grid.y = x, y
    grid.node_flag, grid.bc_1, grid.bc_2, grid.bc_3 = flag, bc1, bc2, bc3
    if nprop:
        grid.nprop = nprop

    # element table
    for i, (a, b, c) in enumerate(grid.in_):
        grid.in_[i] = [new_numbers[a - 1], new_numbers[b - 1],
                       new_numbers[c - 1]]

    # boundary lists
    if grid.obn:
        grid.obn = [0] + [int(new_numbers[n - 1]) for n in grid.obn[1:]]
        grid.obn[0] = grid.obn[-1]
    for a, bn in enumerate(grid.bn):
        if not bn:
            continue
        closed = bn[0] == bn[-1]
        lst = [int(new_numbers[n - 1]) for n in (bn[1:] if closed
                                                 else bn[:])]
        if closed:
            lst = lst + [lst[0]]
        grid.bn[a] = lst


# ======================================================================
# CONNECT.LST
# ======================================================================
def write_connect_lst(grid: Grid, path: str = "CONNECT.LST") -> None:
    """Write nodal connection data (Edit/Node/Xtras).

    One line per node: the node number followed by all connected node
    numbers.
    """
    conn = node_connections(grid)
    with open(path, "w") as f:
        for i, c in enumerate(conn, start=1):
            f.write(f"{i}" + "".join(f" {j}" for j in c) + "\n")
