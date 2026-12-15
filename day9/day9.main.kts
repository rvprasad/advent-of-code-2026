@file:DependsOn("org.jetbrains.kotlinx:kotlinx-collections-immutable-jvm:0.5.2")

import java.io.File
import kotlinx.collections.immutable.*

typealias Cell = Pair<Int, Int>
typealias Board = PersistentMap<Cell, Tile>
typealias Neighbors = Map<Direction, Tile>
typealias Traces = Map<Cell, Cell>

enum class Tile(val c: Char, val time: Int) {
    Pipe('|', 2),
    Dash('-', 3),
    F('F', 5),
    Seven('7', 7),
    L('L', 11),
    J('J', 13),
    Obstacle('#', 0),
    Empty('.', 0)
}

fun readBoard(filename: String) =
    File(filename)
        .readLines()
        .flatMapIndexed { r, s ->
            s.mapIndexed { c, e ->
                Pair(Pair(r, c), Tile.entries.find { it.c == e } ?: Tile.Obstacle)
            }
        }
        .toMap().toPersistentMap()

fun calculateTime(board: Board) =
    board
        .map { [k, e] -> (e.time * (1 + k.first + k.second * 1000)).toLong() }
        .sum()

fun isFree(e: Tile) = e == Tile.Empty

enum class Direction { U, D, L, R }

fun neighboringTilesOf(board: Board, cell: Cell): Neighbors {
    val [r, c] = cell
    return mapOf(
        Direction.U to board.getOrDefault(Pair(r - 1, c), Tile.Obstacle),
        Direction.D to board.getOrDefault(Pair(r + 1, c), Tile.Obstacle),
        Direction.L to board.getOrDefault(Pair(r, c - 1), Tile.Obstacle),
        Direction.R to board.getOrDefault(Pair(r, c + 1), Tile.Obstacle),
    )
}

fun isFillable(board: Board, cell: Cell) =
    isFree(board[cell]!!) &&
            neighboringTilesOf(board, cell)
                .values
                .filterNot(::isFree)
                .isNotEmpty()

fun nonConflictingNeighborsOf(neighbors: Neighbors, onlyFilled: Boolean): Set<Direction> {
    val dot = if (onlyFilled) emptySet() else setOf(Tile.Empty)
    return mapOf(
        Direction.L to setOf(Tile.Obstacle, Tile.Pipe, Tile.Seven, Tile.J) + dot,
        Direction.R to setOf(Tile.Obstacle, Tile.Pipe, Tile.F, Tile.L) + dot,
        Direction.U to setOf(Tile.Obstacle, Tile.Dash, Tile.J, Tile.L) + dot,
        Direction.D to setOf(Tile.Obstacle, Tile.Dash, Tile.F, Tile.Seven) + dot
    ).filter { [k, v] -> v.contains(neighbors[k]) }.keys.toSet()
}

fun connectableNeighborsOf(neighbors: Neighbors, onlyFilled: Boolean): Set<Direction> {
    val dot = if (onlyFilled) emptySet() else setOf(Tile.Empty)
    return mapOf(
        Direction.L to setOf(Tile.Dash, Tile.L, Tile.F) + dot,
        Direction.R to setOf(Tile.Dash, Tile.Seven, Tile.J) + dot,
        Direction.U to setOf(Tile.Pipe, Tile.Seven, Tile.F) + dot,
        Direction.D to setOf(Tile.Pipe, Tile.L, Tile.J) + dot
    ).filter { [k, v] -> v.contains(neighbors[k]) }.keys.toSet()
}

fun fillingsForPart1(board: Board, cell: Cell): Pair<Cell, Tile>? {
    val n = neighboringTilesOf(board, cell)
    val block = nonConflictingNeighborsOf(n, true)
    val conn = connectableNeighborsOf(n, true)
    val tile = if (block.count() == 2) {
        when (block) {
            setOf(Direction.L, Direction.R) -> Tile.Pipe
            setOf(Direction.U, Direction.D) -> Tile.Dash
            setOf(Direction.L, Direction.U) -> Tile.F
            setOf(Direction.R, Direction.U) -> Tile.Seven
            setOf(Direction.L, Direction.D) -> Tile.L
            setOf(Direction.R, Direction.D) -> Tile.J
            else -> null
        }
    } else if (conn.count() == 2) {
        when (conn) {
            setOf(Direction.U, Direction.D) -> Tile.Pipe
            setOf(Direction.L, Direction.R) -> Tile.Dash
            setOf(Direction.R, Direction.D) -> Tile.F
            setOf(Direction.L, Direction.D) -> Tile.Seven
            setOf(Direction.R, Direction.U) -> Tile.L
            setOf(Direction.L, Direction.U) -> Tile.J
            else -> null
        }
    } else null
    return tile?.let { Pair(cell, it) }
}

fun printBoard(board: Board) {
    for (r in 0..(board.keys.map { it.first }.max())) {
        println(
            board.filterKeys { it.first == r }.toList()
                .sortedBy { it.first.second }.map { it.second.c }.joinToString("")
        )
    }
    println()
}

fun solve1(board: Board): Board =
    board.keys
        .filter { isFillable(board, it) }
        .mapNotNull { fillingsForPart1(board, it) }
        .toMap()
        .let { if (it.isEmpty()) board else solve1(board + it) }

fun isEndCell(board: Board, cell: Cell, e:Tile): Boolean {
    val dirs = when (e) {
        Tile.Pipe -> arrayOf(Direction.U, Direction.D)
        Tile.Dash -> arrayOf(Direction.L, Direction.R)
        Tile.F -> arrayOf(Direction.D, Direction.R)
        Tile.Seven -> arrayOf(Direction.D, Direction.L)
        Tile.J -> arrayOf(Direction.U, Direction.L)
        Tile.L -> arrayOf(Direction.U, Direction.R)
        else -> emptyArray()
    }
    val n = neighboringTilesOf(board, cell)
    return e != Tile.Obstacle && !isFree(e) && dirs.any { isFree(n[it]!!) }
}

fun connectedCellsOf(board: Board, cell: Cell) =
    connectableNeighborsOf(neighboringTilesOf(board, cell), true).map {
        when (it) {
            Direction.U -> Pair(cell.first - 1, cell.second)
            Direction.D -> Pair(cell.first + 1, cell.second)
            Direction.L -> Pair(cell.first, cell.second - 1)
            Direction.R -> Pair(cell.first, cell.second + 1)
        }
    }

fun findTraceEnd(board: Board, cell: Cell): Cell {
    fun helper(curr: Cell, prev: Cell?): Cell {
        val connected = connectedCellsOf(board, curr).toSet()
        val next = buildSet {
            addAll(connected)
            remove(curr)
            remove(prev)
        }.firstOrNull()
        return if (next != null) helper(next, curr) else curr
    }
    return helper(cell, null)
}

fun calculatesTracesIn(board: Board): Traces =
    board.filter { isEndCell(board, it.key, it.value) }
        .keys
        .fold(emptyMap<Cell, Cell>()) { acc, cell ->
            if (acc.containsKey(cell)) acc
            else {
                val end = findTraceEnd(board, cell)
                acc + mapOf(cell to end, end to cell)
            }
        }.toMap()

fun fillingsForPart2(board: Board, cell: Cell) =
    if (isFree(board[cell]!!)) {
        val n = neighboringTilesOf(board, cell)
        val connecting = connectableNeighborsOf(n, false)
        val nonConflicting = nonConflictingNeighborsOf(n, false)
        mapOf(
            Tile.Pipe to Pair(setOf(Direction.U, Direction.D), setOf(Direction.L, Direction.R)),
            Tile.Dash to Pair(setOf(Direction.L, Direction.R), setOf(Direction.U, Direction.D)),
            Tile.F to Pair(setOf(Direction.R, Direction.D), setOf(Direction.L, Direction.U)),
            Tile.Seven to Pair(setOf(Direction.L, Direction.D), setOf(Direction.R, Direction.U)),
            Tile.L to Pair(setOf(Direction.R, Direction.U), setOf(Direction.L, Direction.D)),
            Tile.J to Pair(setOf(Direction.L, Direction.U), setOf(Direction.R, Direction.D)),
        ).filterValues { [co, nc] ->
            connecting.containsAll(co) && nonConflicting.containsAll(nc)
        }.keys.map { Pair(cell, it) }
    } else null

fun createsCycle(cell: Cell, board: Board, traces: Traces) =
    with(connectedCellsOf(board, cell)) {
        count() > 1 && traces[this[0]] == this[1]
    }

fun extendBoardAt(board: Board, traces: Traces, cell: Cell): List<Pair<Board, Traces>> {
    return fillingsForPart2(board, cell)?.let { fillings ->
        val cycleGroup = fillings.groupBy { createsCycle(it.first, board + it, traces) }
        val cycles = cycleGroup[true]
        if (cycles != null && traces.count() == 2 && board.values.count(::isFree) == 1) {
            listOf(Pair(board + cycles.first(), emptyMap()))
        } else {
            cycleGroup[false]
                ?.mapNotNull { [c, _] ->
                    val connected = connectedCellsOf(board, c)
                    when (connected.count()) {
                        2 -> {
                            val n1 = connected[0]
                            val n2 = connected[1]
                            val n1End = traces.getValue(n1)
                            val n2End = traces.getValue(n2)
                            traces - n1 - n2 + mapOf(n1End to n2End, n2End to n1End)
                        }

                        1 -> {
                            val n = connected[0]
                            val nEnd = traces.getValue(n)
                            traces - n + mapOf(nEnd to c, c to nEnd)
                        }

                        0 -> traces + Pair(cell, cell)
                        else -> null
                    }
                }
                ?.zip(fillings)
                ?.map { [t, f] -> Pair(board + f, t) }
        }
    } ?: if (isFree(board[cell]!!)) emptyList() else listOf(Pair(board, traces))
}

fun solve2(board: Board): Board {
    val board1 = solve1(board)
    val width = board1.keys.map { it.first }.max()
    return (0..width).flatMap { r ->
        (0..width).map { c -> Cell(r, c) }
    }.fold(listOf(Pair(board1, calculatesTracesIn(board1)))) { acc, cell ->
        acc.flatMap { [b, t] -> extendBoardAt(b, t, cell) }
    }.first { it.second.isEmpty()  }.first
}

val board = readBoard(args[0])
println(calculateTime(solve1(board)))
println(calculateTime(solve2(board)))
