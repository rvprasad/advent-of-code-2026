import java.io.File
import kotlin.io.println

typealias Coordinate = Pair<Int, Int>
typealias Grid = Map<String, Set<String>>
typealias CoordinateMap = Map<String, Coordinate>

fun readGrid(filename: String) =
    File(filename)
        .readLines()
        .map { it.splitToSequence("-", ",") }
        .flatMap {
            val n = it.first()
            it.drop(1).flatMap { x -> listOf(Pair(n, x), Pair(x, n)) }
        }.groupBy({ it.first }, { it.second })
        .mapValues { it.value.toSet() }

fun findAnEdge(grid: Grid): List<String> {
    val corners = grid.keys.filter { grid.getValue(it).count() == 2 }.toSet()

    fun helper(
        edge: List<String>,
        seen: Set<String>,
    ): List<String> {
        val m = edge.last()
        val nextSeen = seen + m
        val n =
            grid
                .getValue(m)
                .first { !nextSeen.contains(it) && grid.getValue(it).count() <= 3 }
        val extendedEdge = edge + n
        return if (corners.contains(n)) extendedEdge else helper(extendedEdge, nextSeen)
    }
    return helper(listOf(corners.first()), emptySet())
}

fun getCoordinateMap(grid: Grid): CoordinateMap {
    fun genCoords(
        edge: List<String>,
        row: Int,
    ) = edge.mapIndexed { idx, e -> Pair(e, Pair(row, idx)) }.toMap()

    fun helper(
        edge: List<String>,
        coords: CoordinateMap,
        row: Int,
        seen: Set<String>,
    ): CoordinateMap {
        val nextCoords = coords + genCoords(edge, row)
        val nextSeen = seen.union(edge)
        val nextEdge =
            edge.mapNotNull { n ->
                grid.getValue(n).firstNotNullOfOrNull {
                    if (nextSeen.contains(it)) null else it
                }
            }
        return if (nextEdge.isEmpty()) nextCoords else helper(nextEdge, nextCoords, row + 1, nextSeen)
    }

    return helper(findAnEdge(grid), emptyMap(), 0, emptySet())
}

fun solve1(coords: CoordinateMap) =
    (coords.values.maxOf { it.first } / 2).let { m: Int ->
        coords.firstNotNullOf { if (it.value.first == m && it.value.second == m) it.key else null }
    }

fun solve2(
    coords: CoordinateMap,
    targetCoords: CoordinateMap,
    node: String,
): Coordinate {
    fun diffCoords(
        c1: Coordinate,
        c2: Coordinate,
    ): Coordinate = Pair(c1.first - c2.first, c1.second - c2.second)

    fun diffAnchors(coords: CoordinateMap) =
        listOf(
            (diffCoords(coords.getValue("1"), coords.getValue("2"))),
            (diffCoords(coords.getValue("1"), coords.getValue("3"))),
        )

    fun flip(coords: CoordinateMap) = coords.mapValues { Coordinate(-it.value.first, it.value.second) }

    fun rotate(coords: CoordinateMap) = coords.mapValues { Coordinate(it.value.second, -it.value.first) }

    val targetDiffs = diffAnchors(targetCoords)
    val transformedCoords =
        generateSequence(coords, ::rotate)
            .take(4)
            .flatMap { listOf(it, flip(it)) }
            .first { diffAnchors(it) == targetDiffs }
    [val rd, val cd] = diffCoords(targetCoords.getValue("1"), transformedCoords.getValue("1"))
    [val r, val c] = transformedCoords.getValue(node)
    return Pair(r + rd, c + cd)
}

val coords = getCoordinateMap(readGrid(args[0]))
println(solve1(coords))
// println(solve2(coords, mapOf("1" to Coordinate(11, 20), "2" to Coordinate(10, 22), "3" to Coordinate(12, 20)), "7"))
println(solve2(coords, mapOf("1" to Coordinate(47, 30), "2" to Coordinate(29, 59), "3" to Coordinate(56, 35)), "2026"))
