package moneystack.model.budget

import java.util.Arrays

/**
  * Looks for many keywords in a text at once, in one pass over the text (Aho-Corasick).
  *
  * Users write both the keywords and the texts. With `String.contains` for each keyword, some long
  * notes and well-chosen keywords could keep a processor busy for almost a minute.
  *
  * The keywords are a tree of characters, whose nodes are numbers. 0 is the root, and -1 means
  * none.
  *
  * @param fallback
  *   where to go on when a node has no child for the next character
  * @param ending
  *   the longest keyword that ends at a node, by its position in the list
  */
final class KeywordSearch private (
    children: KeywordSearch.Children,
    fallback: Array[Int],
    ending: Array[Int],
    keywords: Vector[String]
) {

  import KeywordSearch.NoNode

  def isIn(text: String): Boolean = {
    var node  = 0
    var index = 0
    while (index < text.length && ending(node) == NoNode) {
      node = children.next(node, text.charAt(index), fallback)
      index += 1
    }
    ending(node) != NoNode
  }

  /**
    * The position in the list of the longest keyword in `text`; of several, the first in the list.
    */
  def longestIn(text: String): Option[Int] = {
    var node      = 0
    var bestIndex = NoNode
    text.foreach { character =>
      node = children.next(node, character, fallback)
      val matchedIndex = ending(node)
      if (matchedIndex != NoNode && (bestIndex == NoNode || isBetter(matchedIndex, bestIndex)))
        bestIndex = matchedIndex
    }
    Option.when(bestIndex != NoNode)(bestIndex)
  }

  private def isBetter(one: Int, other: Int): Boolean = {
    val longer = keywords(one).length - keywords(other).length
    longer > 0 || (longer == 0 && one < other)
  }

}

object KeywordSearch {

  private inline val NoNode = -1

  /**
    * An empty keyword is in no text.
    */
  def apply(words: Iterable[String]): KeywordSearch = {
    val keywords = words.toVector
    val size     = keywords.map(_.length).sum + 1
    val children = Children(size)
    val fallback = new Array[Int](size)
    val ending   = filled(size)

    keywords.zipWithIndex.foreach { (keyword, position) =>
      val last = keyword.foldLeft(0)(children.findOrAdd)
      if (last != 0 && ending(last) == NoNode) ending(last) = position
    }

    // From the root down, because the fallback of a node is always less deep than the node
    children.byDepth.foreach { node =>
      val parent = children.parent(node)
      if (parent != 0)
        fallback(node) = children.next(fallback(parent), children.character(node), fallback)
      if (ending(node) == NoNode) ending(node) = ending(fallback(node))
    }
    new KeywordSearch(children, fallback, ending, keywords)
  }

  private def filled(size: Int): Array[Int] = {
    val nodes = new Array[Int](size)
    Arrays.fill(nodes, NoNode)
    nodes
  }

  /**
    * The nodes below each node, in a hash table: a list of them would be slow to look through, and
    * a table with every character for each node would be large.
    */
  private final class Children(size: Int) {

    private val slots = Integer.highestOneBit(size) * 4
    private val table = filled(slots)
    private val depth = new Array[Int](size)
    private var nodes = 1

    val parent: Array[Int]     = new Array[Int](size)
    val character: Array[Char] = new Array[Char](size)

    /**
      * Where the child is in the table, or the free place where it belongs.
      */
    private def slot(from: Int, next: Char): Int = {
      val mixed = (from * 31 + next) * 0x9e3779b9
      var index = (mixed ^ (mixed >>> 15)) & (slots - 1)
      while (
        table(index) != NoNode &&
        (parent(table(index)) != from || character(table(index)) != next)
      ) index = (index + 1) & (slots - 1)
      index
    }

    def findOrAdd(from: Int, next: Char): Int = {
      val index = slot(from, next)
      if (table(index) == NoNode) {
        table(index) = nodes
        parent(nodes) = from
        character(nodes) = next
        depth(nodes) = depth(from) + 1
        nodes += 1
      }
      table(index)
    }

    /**
      * The node after `next`, from `from` or else from its fallbacks.
      */
    def next(from: Int, next: Char, fallback: Array[Int]): Int = {
      var node     = from
      var nextNode = table(slot(node, next))
      while (nextNode == NoNode && node != 0) {
        node = fallback(node)
        nextNode = table(slot(node, next))
      }
      if (nextNode == NoNode) 0 else nextNode
    }

    /**
      * All but the root.
      */
    def byDepth: Array[Int] = Array.range(1, nodes).sortBy(depth(_))

  }

}
