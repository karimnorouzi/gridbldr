"""Node connection graphs for pygridbldr.

Provides the per-node neighbour lists used by several GRID BUILDER
procedures:

- ``node_connections``       neighbours of every node (shared element /
                             shared segment)
- ``node_connections_from_quads``  quad-mesh connection graph, sorted
                             counter-clockwise (basin.f90)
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
from . import iofmt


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
# quad-mesh node connections  (basin.f90 node_connections_from_quads)
# ======================================================================
def node_connections_from_quads(grid: Grid) -> List[List[int]]:
    """Return the per-node neighbour lists for a *quad*-based mesh.

    Mirrors ``node_connections_from_quads`` in basin.f90.  The element
    table stores the quad as **two triangles per quad** (elements
    ``2l-1`` and ``2l`` share the diagonal); each pair ``(in[2l-1],
    in[2l])`` is a quadrilateral ``(i1,i2,i3,i4)``::

        i1 = in[2l-1,1]      i2 = in[2l-1,2]
        i3 = in[2l  ,2]      i4 = in[2l  ,3]

    All six node pairs of the quad become edges of the connection
    graph (``make_list``), so every node is connected to the three
    other corners of its quad (plus, over shared edges, the
    neighbouring quads).

    The neighbours of each node are ordered **counter-clockwise** by
    angle around the node.  For nodes on the outer boundary the first
    neighbour is the *downstream* boundary node (``obn(k+1)`` after
    ``obn(k) == node``), reproducing the Fortran's starting angle 0.

    Returns a list of per-node neighbour lists (1-based).  The node
    numbers in each list are sorted by the CCW angle, exactly like the
    Fortran ``icon``.
    """
    from .geometry import int_angle

    nn = grid.nn
    ne = grid.ne
    # neighbour set + the element each edge came from
    nicon = [0] * nn
    icon: List[List[int]] = [[] for _ in range(nn)]
    eicon: List[List[int]] = [[] for _ in range(nn)]

    def make_list(nel: int, node1: int, node2: int) -> None:
        """make_list (nd.f90): add node2 to node1's list if absent;
        otherwise record that nel shares the edge (eicon slot 2)."""
        i = node1 - 1
        if node2 in icon[i]:
            j = icon[i].index(node2)
            if eicon[i][j] != nel:
                eicon[i][j] = nel
        else:
            nicon[i] += 1
            icon[i].append(node2)
            eicon[i].append(nel)

    for l in range(0, ne, 2):            # loop over quads (pairs of els)
        if l + 1 >= ne:
            break
        i1 = grid.in_[l][0]
        i2 = grid.in_[l][1]
        i3 = grid.in_[l + 1][1]
        i4 = grid.in_[l + 1][2]
        make_list(l + 1, i1, i2)
        make_list(l + 1, i1, i3)
        make_list(l + 1, i1, i4)
        make_list(l + 1, i2, i1)
        make_list(l + 1, i2, i3)
        make_list(l + 1, i2, i4)
        make_list(l + 1, i3, i1)
        make_list(l + 1, i3, i2)
        make_list(l + 1, i3, i4)
        make_list(l + 1, i4, i1)
        make_list(l + 1, i4, i2)
        make_list(l + 1, i4, i3)

    out: List[List[int]] = []
    for i in range(nn):
        if nicon[i] <= 2:
            out.append(icon[i])
            continue
        # pick the starting neighbour: downstream outer-boundary node
        i1 = icon[i][0]
        if grid.obn and (i + 1) in grid.obn:
            for nb in icon[i]:
                if grid.node_flag[nb - 1] & (1 << iofmt.OUT_BNDY):
                    for k in range(1, len(grid.obn) - 1):
                        if grid.obn[k] == i + 1 and grid.obn[k + 1] == nb:
                            i1 = nb
                            break
        # angle of each neighbour around node i (degrees CCW from i1)
        angles = [0.0 if nb == i1 else int_angle(
            grid.x[nb - 1], grid.y[nb - 1],
            grid.x[i], grid.y[i],
            grid.x[i1 - 1], grid.y[i1 - 1]) for nb in icon[i]]
        order = sorted(range(nicon[i]), key=lambda k: angles[k])
        out.append([icon[i][k] for k in order])
    return out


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
