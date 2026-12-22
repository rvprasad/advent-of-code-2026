import java.io.File
import java.util.TreeMap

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

class CustomPriorityQueue<K> {
    val container = TreeMap<Int, MutableList<K>>()

    fun offer(o: K, priority: Int, oldPriority: Int) {
        container[oldPriority]?.let {
            if (it.remove(o) && it.isEmpty())
                container.remove(oldPriority)
        }
        container.getOrPut(priority) { mutableListOf() }.add(0, o)
    }

    fun poll(): K {
        [val key, val value] = container.firstEntry()
        return value.removeFirst().also {
            if (value.isEmpty()) container.remove(key)
        }
    }
}

fun solver2(graph: Graph): Int {
    fun neighborsOf(node: FatNode) =
        listOf(Pair(-1, 0), Pair(1, 0), Pair(0, 1), Pair(0, -1)).map { [rd, cd] ->
            node.map { old ->
                val new = Pair(old.first + rd, old.second + cd)
                if (graph.containsKey(new)) new else old
            }.toSet()
        }.distinct()

    val shelters = graph.filter { it.value.first == 'S' }.keys
    val cell2Distance = bfs(graph, shelters, shelters.associateWith { 0 }, 1)
    val maxx = graph.count()
    val h = { c: FatNode -> c.map { cell2Distance[it]!! }.max() }
    val start = graph.filter { it.value.first == '@' }.keys
    val f = mutableMapOf(start to h(start)).withDefault { maxx }
    val g = mutableMapOf(start to 0).withDefault { maxx }
    val open = CustomPriorityQueue<FatNode>()
    var curr: FatNode

    open.offer(start, f[start]!!, 0)
    do {
        curr = open.poll()
        val gOfCurr = g[curr]!!
        val newGOfS = gOfCurr + 1
        neighborsOf(curr).filter { newGOfS < g.getValue(it) && it != curr }
            .forEach { s ->
                val newFOfS = newGOfS + h(s)
                open.offer(s, newFOfS, f.getValue(s))
                f[s] = newFOfS
                g[s] = newGOfS
            }
    } while (curr != shelters)

    return g[curr]!!
}

val graphs = readGraphs(args[0])
println(graphs.map(::solver1).reduce { a, b -> a * b })
println(graphs.map(::solver2).reduce { a, b -> a * b })
