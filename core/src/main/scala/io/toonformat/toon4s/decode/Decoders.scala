package io.toonformat.toon4s
package decode

import io.toonformat.toon4s.JsonValue

/**
 * Materializes TOON documents into [[JsonValue]] trees using the shared [[IncrementalDecoder]]
 * transition model.
 *
 * Every nested object, list and table reads its lines through a [[Scope]], and the root checks that
 * no line is left over. So a line is either decoded or an error, never skipped.
 */
object Decoders {

  def decode(input: String, options: DecodeOptions): JsonValue = {
    val isStrict = options.strictness == Strictness.Strict
    IncrementalDecoder.materialize(LineSource.fromString(input, options.indent, isStrict), options)
  }

  def decodeScan(scan: ScanResult, options: DecodeOptions): JsonValue =
    IncrementalDecoder.materialize(LineSource.fromScanResult(scan), options)

  private[toon4s] def decode(in: java.io.Reader, options: DecodeOptions): JsonValue = {
    val isStrict = options.strictness == Strictness.Strict
    IncrementalDecoder.materialize(LineSource.fromReader(in, options.indent, isStrict), options)
  }

}
