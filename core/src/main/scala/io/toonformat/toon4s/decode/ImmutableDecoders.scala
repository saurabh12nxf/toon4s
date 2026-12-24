package io.toonformat.toon4s
package decode

import scala.annotation.tailrec
import scala.collection.immutable.VectorMap

import io.toonformat.toon4s.{DecodeOptions, Delimiter, JsonValue, Strictness}
import io.toonformat.toon4s.JsonValue.{JArray, JNull, JObj, JString}
import io.toonformat.toon4s.decode.cursor.ImmutableLineCursor
import io.toonformat.toon4s.error.DecodeError
import io.toonformat.toon4s.internal.{ParsedTabularHeader, TabularLayout}

/**
 * Immutable decoders using ImmutableLineCursor.
 *
 * ==Design: Pure functional programming + State Monad==
 *
 * This object provides purely functional decoders that use [[cursor.ImmutableLineCursor]] instead
 * of mutable [[LineCursor]]. All operations return new cursor states, making the code referentially
 * transparent and easier to reason about.
 *
 * ==Strategy==
 * Instead of replacing the existing [[Decoders]] object (which works and is battle-tested), we
 * provide an alternative implementation that demonstrates the immutable pattern. Users can choose
 * which style to use.
 *
 * ==Benefits==
 *   - Referential transparency
 *   - Safe concurrent access
 *   - Backtracking capabilities
 *   - Easier testing and debugging
 *
 * ==Trade-offs==
 *   - Slightly more allocations (creating new cursor instances)
 *   - More complex type signatures (must thread cursor through operations)
 *
 * @example
 *   {{{
 * val result = ImmutableDecoders.decode(toonInput, DecodeOptions())
 * // Same API as Decoders, but uses immutable cursor internally
 *   }}}
 */
object ImmutableDecoders {

  /**
   * Decode TOON input using immutable cursor.
   *
   * ==Entry Point==
   * Main entry point that delegates to decodeScan.
   *
   * @param input
   *   TOON format input
   * @param options
   *   Decode options
   * @return
   *   Decoded JsonValue
   */
  def decode(input: String, options: DecodeOptions): JsonValue = {
    val isStrict = options.strictness == Strictness.Strict
    val scan = Scanner.toParsedLines(input, options.indent, isStrict)
    decodeScan(scan, options)
  }

  /**
   * Decode from scan result using immutable cursor.
   *
   * ==Pure Functional Entry Point==
   * Creates immutable cursor and starts decoding.
   *
   * @param scan
   *   Scan result with parsed lines
   * @param options
   *   Decode options
   * @return
   *   Decoded JsonValue
   */
  def decodeScan(scan: ScanResult, options: DecodeOptions): JsonValue = {
    if (scan.lines.isEmpty) JObj(VectorMap.empty)
    else {
      val cursor = ImmutableLineCursor.fromScanResult(scan)
      val isStrict = options.strictness == Strictness.Strict
      implicit val strictness: Strictness = options.strictness

      // Check for root array
      cursor.peek match {
      case Some(first) if isArrayHeaderAfterHyphen(first.content) =>
        Parser.parseTabularHeaderLine(first.content, Delimiter.Comma, isStrict) match {
        case Some((header, inline)) =>
          val (result, _) =
            decodeArrayFromHeader(
              header,
              inline,
              cursor.advance,
              0,
              options,
              1,
              allowFallback = false,
            )
          result
        case None =>
          if (scan.lines.length == 1 && !isKeyValueLine(first))
            parsePrimitiveWithValidation(first.content.trim, options)
          else {
            val (obj, _) = decodeObject(cursor, 0, options)
            obj
          }
        }
      case Some(line) if scan.lines.length == 1 && !isKeyValueLine(line) =>
        parsePrimitiveWithValidation(line.content.trim, options)
      case _ =>
        val (obj, _) = decodeObject(cursor, 0, options)
        obj
      }
    }
  }

  /**
   * Parse primitive with validation.
   *
   * ==Pure function==
   *
   * @param token
   *   Token to parse
   * @param options
   *   Decode options
   * @return
   *   JsonValue
   */
  private def parsePrimitiveWithValidation(token: String, options: DecodeOptions): JsonValue = {
    Validation.validateStringLength(token.length, options)
    val result = Parser.parsePrimitiveToken(token)
    result match {
    case JString(s) => Validation.validateStringLength(s.length, options)
    case _          => ()
    }
    result
  }

  /**
   * Check if line is key-value format.
   *
   * ==Pure predicate function==
   *
   * @param line
   *   Parsed line
   * @return
   *   true if line contains key-value syntax
   */
  private def isKeyValueLine(line: ParsedLine): Boolean =
    isKeyValueContent(line.content)

  private def isKeyValueContent(content: String): Boolean = {
    content.headOption match {
    case Some('"') =>
      val closing = Parser.findClosingQuote(content, 0)
      closing != -1 && content.substring(closing + 1).contains(Constants.Colon)
    case _ => content.contains(Constants.Colon)
    }
  }

  private def isListItemContent(content: String): Boolean =
    content == Constants.ListItemMarker || content.startsWith(Constants.ListItemPrefix)

  /**
   * Check if content is array header after hyphen.
   *
   * ==Delegation to Parser==
   *
   * @param content
   *   Line content
   * @return
   *   true if array header format
   */
  private def isArrayHeaderAfterHyphen(content: String): Boolean =
    Parser.isArrayHeaderAfterHyphen(content)

  /**
   * Decode object from cursor.
   *
   * ==Immutable State Threading==
   * Returns tuple of (result, updated cursor).
   *
   * @param cursor
   *   Current cursor position
   * @param baseDepth
   *   Base depth level
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeObject(
      cursor: ImmutableLineCursor,
      baseDepth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    Validation.validateDepth(baseDepth, options)
    decodeObjectFields(cursor, baseDepth, options, VectorMap.empty)
  }

  private def decodeObjectFields(
      cursor: ImmutableLineCursor,
      baseDepth: Int,
      options: DecodeOptions,
      initialAcc: VectorMap[String, JsonValue],
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    @tailrec
    def collectFields(
        current: ImmutableLineCursor,
        acc: VectorMap[String, JsonValue],
    ): (VectorMap[String, JsonValue], ImmutableLineCursor) = {
      current.peek match {
      case Some(line) if line.depth == baseDepth =>
        val (kvParse, nextCursor) = parseKeyValue(current, baseDepth, options)
        collectFields(nextCursor, acc + (kvParse.key -> kvParse.value))

      case _ => (acc, current)
      }
    }

    val (fields, finalCursor) = collectFields(cursor, initialAcc)
    (JObj(fields), finalCursor)
  }

  private def decodeListItem(
      line: ParsedLine,
      nextCursor: ImmutableLineCursor,
      depth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val isStrict = strictness == Strictness.Strict
    val content =
      if (line.content == Constants.ListItemMarker) ""
      else line.content.substring(Constants.ListItemPrefix.length).trim

    if (content.isEmpty) (JObj(VectorMap.empty), nextCursor)
    else
      Parser.parseTabularHeaderLine(content, Delimiter.Comma, isStrict) match {
      case Some((header, inline)) if header.info.key.isEmpty =>
        if (header.hasExplicitFields)
          Scope.reject(line, "A table in a list needs a key")
        decodeArrayFromHeader(header, inline, nextCursor, depth, options, 1, allowFallback = false)

      case _ if !isKeyValueContent(content) =>
        (parsePrimitiveWithValidation(content, options), nextCursor)

      case _ =>
        val firstDepth = depth + 1
        Validation.validateDepth(firstDepth, options)
        val (first, afterFirst) = parseKeyValueContent(content, nextCursor, firstDepth, options)
        decodeObjectFields(afterFirst, firstDepth, options, VectorMap(first.key -> first.value))
      }
  }

  /**
   * Parse key-value pair.
   *
   * ==Immutable state handling==
   * Parses key, value, and returns updated cursor.
   *
   * @param cursor
   *   Current cursor
   * @param baseDepth
   *   Base depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (KeyValueParse, updated cursor)
   */
  private def parseKeyValue(
      cursor: ImmutableLineCursor,
      baseDepth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (KeyValueParse, ImmutableLineCursor) = {
    val (lineOpt, nextCursor) = cursor.next

    lineOpt match {
    case Some(line) =>
      parseKeyValueContent(line.content, nextCursor, baseDepth, options)

    case None => throw DecodeError.Unexpected("Unexpected end of input")
    }
  }

  private def parseKeyValueContent(
      content: String,
      nextCursor: ImmutableLineCursor,
      baseDepth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (KeyValueParse, ImmutableLineCursor) = {
    val isStrict = options.strictness == Strictness.Strict
    Parser.parseTabularHeaderLine(content, Delimiter.Comma, isStrict) match {
    case Some((header, inline)) if header.info.key.nonEmpty =>
      val (value, finalCursor) =
        decodeArrayFromHeader(
          header,
          inline,
          nextCursor,
          baseDepth,
          options,
          1,
          allowFallback = false,
        )
      (KeyValueParse(header.info.key.get, value, baseDepth), finalCursor)
    case _ =>
      val (key, restIdx) = Parser.parseKeyToken(content, 0)
      val rest = content.substring(restIdx).trim

      if (rest.nonEmpty) {
        // Inline value
        val value = parsePrimitiveWithValidation(rest, options)
        (KeyValueParse(key, value, baseDepth), nextCursor)
      } else {
        // Value on next line(s)
        val (value, finalCursor) = decodeValue(nextCursor, baseDepth + 1, options)
        (KeyValueParse(key, value, baseDepth), finalCursor)
      }
    }
  }

  /**
   * Decode value from cursor.
   *
   * ==Pattern matching + State threading==
   *
   * @param cursor
   *   Current cursor
   * @param depth
   *   Current depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeValue(
      cursor: ImmutableLineCursor,
      depth: Int,
      options: DecodeOptions,
      listContext: Boolean = false,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val isStrict = strictness == Strictness.Strict
    cursor.peek match {
    case Some(line) if line.depth < depth =>
      // Empty value
      (JNull, cursor)

    case Some(line) if line.depth == depth =>
      val content = line.content

      if (listContext && isListItemContent(content))
        decodeListItem(line, cursor.advance, depth, options)
      else
        // Check for keyless array/keyed header (keyed headers with a field key are object fields)
        Parser.parseTabularHeaderLine(content, Delimiter.Comma, isStrict) match {
        case Some((header, inline)) if header.info.key.isEmpty =>
          val rowOffset = if (listContext && header.hasExplicitFields) 2 else 1
          val allowFallback = listContext && rowOffset > 1
          decodeArrayFromHeader(
            header,
            inline,
            cursor.advance,
            depth,
            options,
            rowOffset,
            allowFallback,
          )

        case None if content.startsWith(Constants.ListItemPrefix) =>
          // List array
          decodeListArray(cursor, depth, options)

        case _ =>
          // Object or primitive
          if (isKeyValueLine(line)) decodeObject(cursor, depth, options)
          else {
            val value = parsePrimitiveWithValidation(content.trim, options)
            (value, cursor.advance)
          }
        }

    case None =>
      // End of input
      (JNull, cursor)

    case _ =>
      throw DecodeError.Unexpected(s"Unexpected depth at line ${cursor.position}")
    }
  }

  /**
   * Decode array from header.
   *
   * ==Array decoding with state threading==
   *
   * @param header
   *   Array header info
   * @param inline
   *   Optional inline values
   * @param cursor
   *   Current cursor
   * @param baseDepth
   *   Base depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeArrayFromHeader(
      header: ParsedTabularHeader,
      inline: Option[String],
      cursor: ImmutableLineCursor,
      baseDepth: Int,
      options: DecodeOptions,
      rowDepthOffset: Int,
      allowFallback: Boolean,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val info = header.info
    Validation.validateDeclaredLength(info.length, options)

    inline match {
    case Some(values) =>
      // Inline array: arr[3]: 1,2,3
      val tokens = Parser.parseDelimitedValues(values, info.delimiter)
      Validation.assertExpectedCount(tokens.length, info.length, "array items")
      val elements = tokens.map(t => parsePrimitiveWithValidation(t.trim, options))
      (JArray(elements), cursor)

    case None if header.isKeyed =>
      decodeKeyedTableWithFallback(
        cursor,
        header,
        baseDepth,
        options,
        rowDepthOffset,
        allowFallback,
      )

    case None if header.hasExplicitFields =>
      // Tabular array
      decodeTabularArrayWithFallback(
        cursor,
        header,
        baseDepth,
        options,
        rowDepthOffset,
        allowFallback,
      )

    case None =>
      // List array
      decodeListArrayWithLength(cursor, info.length, baseDepth, options)
    }
  }

  /**
   * Decode list array with known length.
   *
   * @param cursor
   *   Current cursor
   * @param expectedLength
   *   Expected length
   * @param baseDepth
   *   Base depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeListArrayWithLength(
      cursor: ImmutableLineCursor,
      expectedLength: Int,
      baseDepth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val itemDepth = baseDepth + 1

    @tailrec
    def collectItems(
        current: ImmutableLineCursor,
        acc: Vector[JsonValue],
        count: Int,
    ): (Vector[JsonValue], ImmutableLineCursor) = {
      if (count >= expectedLength) (acc, current)
      else {
        current.peek match {
        case Some(line) if line.depth == itemDepth =>
          val (value, nextCursor) = decodeValue(current, itemDepth, options, listContext = true)
          collectItems(nextCursor, acc :+ value, count + 1)

        case _ => (acc, current)
        }
      }
    }

    val (items, finalCursor) = collectItems(cursor, Vector.empty, 0)
    Validation.assertExpectedCount(items.length, expectedLength, "list array items")
    (JArray(items), finalCursor)
  }

  /**
   * Decode list array without length header.
   *
   * @param cursor
   *   Current cursor
   * @param depth
   *   Current depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeListArray(
      cursor: ImmutableLineCursor,
      depth: Int,
      options: DecodeOptions,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    @tailrec
    def collectItems(
        current: ImmutableLineCursor,
        acc: Vector[JsonValue],
    ): (Vector[JsonValue], ImmutableLineCursor) = {
      current.peek match {
      case Some(line)
          if line.depth == depth && line.content.startsWith(Constants.ListItemPrefix) =>
        val (value, nextCursor) = decodeValue(current, depth, options, listContext = true)
        collectItems(nextCursor, acc :+ value)

      case _ => (acc, current)
      }
    }

    val (items, finalCursor) = collectItems(cursor, Vector.empty)
    (JArray(items), finalCursor)
  }

  /**
   * Decode tabular array.
   *
   * @param cursor
   *   Current cursor
   * @param header
   *   Array header with fields
   * @param baseDepth
   *   Base depth
   * @param options
   *   Decode options
   * @param strictness
   *   Strictness mode
   * @return
   *   Tuple of (JsonValue, updated cursor)
   */
  private def decodeTabularArray(
      cursor: ImmutableLineCursor,
      header: ParsedTabularHeader,
      baseDepth: Int,
      options: DecodeOptions,
      rowDepthOffset: Int,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val info = header.info
    val expectedWidth = TabularLayout.leafCount(header.fields)
    val declaredDepth = baseDepth + rowDepthOffset
    val rowDepth = cursor.peek.map(_.depth).filter(_ > baseDepth).getOrElse(declaredDepth)

    @tailrec
    def collectRows(
        current: ImmutableLineCursor,
        acc: Vector[JsonValue],
        count: Int,
    ): (Vector[JsonValue], ImmutableLineCursor) =
      current.peek match {
      case Some(line)
          if line.depth == rowDepth &&
            !line.content.startsWith(Constants.ListItemPrefix) &&
            Validation.isDataRow(line.content, info.delimiter) =>
        Validation.validateNextItem(count, info.length, "tabular rows", options)
        val values = Parser.parseDelimitedValues(line.content, info.delimiter)
        Validation.validateTabularRowWidth(values.length, expectedWidth)
        val jsonVals = Parser.mapRowValuesToPrimitives(values)
        val obj = TabularLayout.materializeRow(jsonVals, header.fields)
        collectRows(current.advance, acc :+ obj, count + 1)

      case _ => (acc, current)
      }

    val (rows, finalCursor) = collectRows(cursor, Vector.empty, 0)
    Validation.assertExpectedCount(rows.length, info.length, "tabular rows")
    (JArray(rows), finalCursor)
  }

  private def decodeTabularArrayWithFallback(
      cursor: ImmutableLineCursor,
      header: ParsedTabularHeader,
      baseDepth: Int,
      options: DecodeOptions,
      primaryOffset: Int,
      allowFallback: Boolean,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val effectiveOffset = resolveRowDepthOffset(cursor, baseDepth, primaryOffset, allowFallback)
    decodeTabularArray(cursor, header, baseDepth, options, effectiveOffset)
  }

  private def resolveRowDepthOffset(
      cursor: ImmutableLineCursor,
      baseDepth: Int,
      primaryOffset: Int,
      allowFallback: Boolean,
  ): Int =
    if (!allowFallback) primaryOffset
    else
      cursor.peek.map(_.depth) match {
      case Some(d) if d > baseDepth && d != baseDepth + primaryOffset => d - baseDepth
      case _                                                          => primaryOffset
      }

  private def decodeKeyedTableWithFallback(
      cursor: ImmutableLineCursor,
      header: ParsedTabularHeader,
      baseDepth: Int,
      options: DecodeOptions,
      primaryOffset: Int,
      allowFallback: Boolean,
  )(implicit strictness: Strictness): (JsonValue, ImmutableLineCursor) = {
    val effectiveOffset = resolveRowDepthOffset(cursor, baseDepth, primaryOffset, allowFallback)
    val info = header.info
    val declaredDepth = baseDepth + effectiveOffset
    val rowDepth = cursor.peek.map(_.depth).filter(_ > baseDepth).getOrElse(declaredDepth)

    @tailrec
    def collectEntries(
        current: ImmutableLineCursor,
        acc: VectorMap[String, JsonValue],
        count: Int,
    ): (VectorMap[String, JsonValue], ImmutableLineCursor) =
      current.peek match {
      case Some(line) if line.depth < declaredDepth =>
        (acc, current)
      case Some(line) if line.depth != rowDepth =>
        Scope.reject(line, s"Expected a line at depth $rowDepth, but found depth ${line.depth}")
      case Some(line) =>
        Validation.validateNextItem(count, info.length, "keyed entry rows", options)
        val (entryKey, cells) = TabularRows.parseEntryRow(line, header)
        if (options.strictness == Strictness.Strict && acc.contains(entryKey))
          Scope.reject(line, s"Duplicate entry key '$entryKey' in keyed tabular object")
        val jsonVals = Parser.mapRowValuesToPrimitives(cells)
        val entryObj = TabularLayout.materializeRow(jsonVals, header.fields)
        collectEntries(current.advance, acc.updated(entryKey, entryObj), count + 1)
      case None =>
        (acc, current)
      }

    val (entries, finalCursor) = collectEntries(cursor, VectorMap.empty, 0)
    Validation.assertExpectedCount(entries.size, info.length, "keyed entry rows")
    (JObj(entries), finalCursor)
  }

  /**
   * Key-value parse result.
   *
   * ==Internal data structure==
   *
   * @param key
   *   Parsed key
   * @param value
   *   Parsed value
   * @param followDepth
   *   Depth to continue parsing at
   */
  final private case class KeyValueParse(key: String, value: JsonValue, followDepth: Int)

}
