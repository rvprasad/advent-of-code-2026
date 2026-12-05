
import java.io.File

fun readGrid(filename: String) =
    File(filename).readLines().flatMapIndexed { r, l ->
        l.trim().mapIndexed { c, e -> Triple(r, c, e) }
    }

data class Point(
    val r: Int,
    val c: Int,
)

fun solve(
    positions: Set<Point>,
    isSquare: ((Point, Point, Set<Point>) -> Boolean),
) = positions
    .flatMap { p1 -> positions.map { Pair(p1, it) } }
    .filter { p ->
        val (p1, p2) = p
        p1 != p2 && p1.r <= p2.r && p1.c <= p2.c && isSquare(p1, p2, positions)
    }.count()

fun isSquare1(
    p1: Point,
    p2: Point,
    positions: Set<Point>,
) = (p2.r - p1.r) == (p2.c - p1.c) &&
    positions.contains(Point(p1.r, p2.c)) &&
    positions.contains(Point(p2.r, p1.c))

fun isSquare2(
    p1: Point,
    p2: Point,
    positions: Set<Point>,
): Boolean {
    val dr = p2.r - p1.r
    val dc = p2.c - p1.c
    return p1.r < p2.r &&
        positions.contains(Point(p2.r + dc, p2.c - dr)) &&
        positions.contains(Point(p1.r + dc, p1.c - dr))
}

val positions =
    readGrid(args[0])
        .filter { it.third == '#' }
        .map { Point(it.first, it.second) }
        .toSet()
println(solve(positions, ::isSquare1))
println(solve(positions, ::isSquare2))
