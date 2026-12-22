import org.jetbrains.kotlin.com.google.common.math.IntMath.pow
import java.io.File

typealias Cell = Pair<Int, Int>
typealias Paths = Map<Cell, Map<Cell, Long>>

data class Room(
    val recursive: List<String>,
    val paths: Paths
)

fun neighborsOf(n: Cell): List<Cell> {
    val [r, c] = n
    return listOf(Pair(r - 1, c), Pair(r + 1, c), Pair(r, c - 1), Pair(r, c + 1))
}

fun pathsIn(grid: List<String>): Paths {
    fun emptyNeighbors(n: Cell) =
        neighborsOf(n).filter { [r, c] ->
            grid.getOrElse(r) { "" }.getOrElse(c) { '#' } == '.'
        }.toSet()

    fun findPathToDoors(s: Cell, doors: List<Cell>): Map<Cell, Long> {
        var currs = listOf(s)
        val visited = mutableSetOf(s)
        var dist = 1L
        val door2Dist = mutableMapOf<Cell, Long>()
        while (currs.isNotEmpty()) {
            currs = currs.flatMap(::emptyNeighbors).filterNot { visited.contains(it) }
            visited.addAll(currs)
            currs.filter { doors.contains(it) }.forEach { door2Dist[it] = dist }
            dist += 1
        }
        return door2Dist.toMap()
    }

    val width = grid.count()
    val doors = listOf(
        Pair(0, grid.first().indexOf('.')),
        Pair(width - 1, grid.last().indexOf('.')),
        Pair(grid.map { it[0] }.indexOf('.'), 0),
        Pair(grid.map { it[width - 1] }.indexOf('.'), width - 1)
    )
    return doors.associateWith { findPathToDoors(it, doors) }.filterValues { it.isNotEmpty() }
}

fun readRooms(filename: String) =
    Regex("Room (\\w):\\s+([\\d\\w\\n]+)\\n([#\\.\\n]+)\\s*")
        .findAll(File(filename).readText().trim())
        .map { it.groupValues.drop(1) }
        .associate {
            Pair(it[0][0], Room(it[1].trim().lines(), pathsIn(it[2].trim().lines())))
        }

fun solve(instructions: List<(Int) -> Int>, presses: Int, isInLimit: (Int) -> Boolean): Int {
    fun helper(seen: Set<Int>, worklist: List<Int>, n: Int): Int =
        if (n == 0 || worklist.isEmpty()) {
            seen.sum()
        } else {
            val nextNums = worklist.flatMap { v -> instructions.map { it(v) } }
                .filter(isInLimit)
                .filterNot(seen::contains)
            helper(seen.union(nextNums), nextNums, n - 1)
        }
    return helper(setOf(0), listOf(0), presses)
}

fun translate(paths: Paths, orgR: Int, orgC: Int): Paths {
    fun f(v: Cell) = Pair(v.first + orgR, v.second + orgC)
    return paths.asIterable().fold(emptyMap()) { acc, kv ->
        acc + Pair(f(kv.key), kv.value.mapKeys { [k, _] -> f(k) })
    }
}

fun translatePaths(pathsMatrix: List<List<Paths>>, width: Int) =
    pathsMatrix.mapIndexed { r, row ->
        row.mapIndexed { c, paths ->
            translate(paths, r * width, c * width)
        }
    }

fun extendedPathsFrom(src: Cell, paths: Paths): Map<Cell, Long> {
    fun extendPathFrom(s: Cell, l1: Long) =
        neighborsOf(s)
            .filter(paths::containsKey)
            .flatMap { n -> paths[n]!!.map { [t, l2] -> Pair(t, l1 + l2 + 1) } }

    val currs = paths[src]!!.toList().toMutableList()
    val trgs = mutableMapOf<Cell, Long>()
    val visited = mutableSetOf(src)
    while (currs.isNotEmpty()) {
        [val n, val l] = currs.removeFirst()
        if (!visited.contains(n)) {
            val succs = extendPathFrom(n, l)
            currs.addAll(succs)
            visited.add(n)
            if (succs.isEmpty()) trgs[n] = l
        }
    }
    return trgs.toMap()
}

fun combinePaths(pathsMatrix: List<List<Paths>>, width: Int): Paths {
    val edge = setOf(0, width - 1)
    fun isOnEdge(c: Cell) = edge.contains(c.first) || edge.contains(c.second)

    val paths = pathsMatrix.flatten().reduce { a, b -> a + b }
    return paths.filterKeys(::isOnEdge)
        .mapValues { [s, _] -> extendedPathsFrom(s, paths) }
        .mapValues { [_, trgs] -> trgs.filterKeys(::isOnEdge) }
        .filterValues { it.isNotEmpty() }
}

fun doExpansion(name: Char, numRecs: Int, rooms: Map<Char, Room>): Paths {
    val memory = mutableMapOf<Pair<Char, Int>, Paths>()

    fun helper(name: Char, numRecs: Int): Paths {
        val pair = Pair(name, numRecs)
        if (memory.containsKey(pair)) return memory[pair]!!

        val room = rooms[name]!!
        val recMode = room.recursive
        val expander = if (numRecs == 0) { row: String -> row.map { rooms[it]!!.paths } }
        else { row: String -> row.map { helper(it, numRecs - 1) } }
        val pathsMatrix = recMode.map(expander)
        val roomWidth = recMode.count()
        val expandedCellWidth = pow(roomWidth, numRecs + 1)
        val translatedPaths = translatePaths(pathsMatrix, expandedCellWidth)
        val combinedPaths = combinePaths(translatedPaths, expandedCellWidth * roomWidth)
        memory[pair] = combinedPaths
        return combinedPaths
    }

    return helper(name, numRecs)
}

fun solve(rooms: Map<Char, Room>, room: Char, numRecursiveExpansions: Int): Long {
    val maxCols = pow(rooms[room]!!.recursive.count(), numRecursiveExpansions + 2) - 1
    return doExpansion(room, numRecursiveExpansions, rooms)
        .flatMap { [s, v] -> v.map { [t, l] -> Triple(s, t, l) } }
        .filter { (val first, val second) -> first.second == 0 && second.second == maxCols }
        .minByOrNull { it.third }!!
        .third
}

val rooms = readRooms(args[0])
println(solve(rooms, 'T', 8))