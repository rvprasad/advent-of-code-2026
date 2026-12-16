import java.io.File
import java.util.PriorityQueue

typealias Node = Pair<Int, Int>
typealias Node2Distance = Map<Node, Int>
typealias Graph = Map<Node, Pair<Char, Set<Node>>>
typealias FatNode = Set<Node>

fun readGraphs(filename: String): List<Graph> =
    File(filename).readText().trim().split("\n\n").map { str ->
        val cells = str.trim().split("\n")
            .flatMapIndexed { r, line ->
                line.mapIndexed { c, e ->
                    Triple(r, c, e)
                }
            }
            .filter { [_, _, v] -> v != '#' }
        cells.map { (val r = first, val c = second, val e = third) ->
            Pair(Pair(r, c), Pair(e, cells.filter { [or, oc, _] ->
                (oc == c && (or == r - 1 || or == r + 1)) ||
                        (or == r && (oc == c - 1 || oc == c + 1))
            }.map { Pair(it.first, it.second) }.toSet()))
        }.toMap()
    }.toList()

fun bfs(graph: Graph, currs: Collection<Node>, distances: Map<Node, Int>, dist: Int): Map<Node, Int> {
    val succs = currs.flatMap { graph[it]!!.second }.filterNot { distances.containsKey(it) }
    return if (succs.isEmpty()) distances
    else
        bfs(graph, succs, succs.fold(distances) { acc, n ->
            if (dist < distances.getOrDefault(n, graph.count()))
                acc + Pair(n, dist)
            else acc
        }, dist + 1)
}

fun solver1(graph: Graph): Long {
    val starts = graph.filter { it.value.first == 'S' }.keys
    return bfs(graph, starts, starts.associateWith { 0 }, 1)
        .filter { [k, _] -> graph[k]!!.first == '@' }
        .values
        .sum()
        .toLong()
}

fun solver2(graph: Graph): Int {
    fun neighborsOf(node: FatNode) =
        (listOf(-1, 1).map { rd ->
            node.map { [r, c] -> Pair(Pair(r, c), Pair(r + rd, c)) }
        } + listOf(-1, 1).map { cd ->
            node.map { [r, c] -> Pair(Pair(r, c), Pair(r, c + cd)) }
        }).map {
            it.map { [oc, nc] -> if (graph.containsKey(nc)) nc else oc }.toSet()
        }.distinct()

    val shelters = graph.filter { it.value.first == 'S' }.keys
    val cell2Distance = bfs(graph, shelters, shelters.associateWith { 0 }, 1)
    val maxx = graph.count()
    val h = { c: FatNode -> c.map { cell2Distance[it]!! }.max() }
    val start = graph.filter { it.value.first == '@' }.keys
    val f = mutableMapOf(start to h(start))
    val g = mutableMapOf(start to 0)
    val open = PriorityQueue<Set<Node>> { a, b -> f.getOrDefault(a, maxx) - f.getOrDefault(b, maxx) }
    var curr: FatNode

    open.offer(start)
    do {
        curr = open.poll()
        val newGOfS = g[curr]!! + 1
        for (s in neighborsOf(curr)) {
            if (newGOfS < g.getOrDefault(s, maxx)) {
                f[s] = g[curr]!! + h(s)
                g[s] = newGOfS
                open.offer(s)
            }
        }
    } while (curr != shelters)

    return g[curr]!!
}

val graphs = readGraphs(args[0])
println(graphs.map(::solver1).reduce { a, b -> a * b })
println(graphs.map(::solver2).reduce { a, b -> a * b })
