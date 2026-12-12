package org.openapitools.client.core

import java.net.{URI, URISyntaxException}
import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter
import com.github.plokhotnyuk.jsoniter_scala.core.*

trait AdditionalTypeSerializers:

  implicit final lazy val URICodec: JsonValueCodec[URI] = new JsonValueCodec[URI]:
    def nullValue: URI = null
    def decodeValue(in: JsonReader, default: URI): URI =
      try
        val uriString = in.readString(null)
        if (uriString != null) new URI(uriString) else default
      catch
        case e: URISyntaxException =>
          in.decodeError(s"Invalid URI syntax: ${e.getMessage}")

    def encodeValue(uri: URI, out: JsonWriter): Unit =
      if (uri != null) out.writeVal(uri.toString)
      else out.writeNull()

  /** format: date-time is RFC 3339, which requires seconds: jsoniter's own writer drops zero
    * seconds (`12:10Z`), so values are written as `12:10:00Z`. Reading stays jsoniter's.
    */
  implicit final lazy val OffsetDateTimeCodec: JsonValueCodec[OffsetDateTime] = new JsonValueCodec[OffsetDateTime]:
    def nullValue: OffsetDateTime = null
    def decodeValue(in: JsonReader, default: OffsetDateTime): OffsetDateTime = in.readOffsetDateTime(default)
    def encodeValue(x: OffsetDateTime, out: JsonWriter): Unit =
      if (x != null) out.writeVal(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(x))
      else out.writeNull()

  /** format: byte (OAS 3.1: contentEncoding: base64) is base64 text in JSON (RFC 4648, with
    * padding), not jsoniter's default array of numbers.
    */
  implicit final lazy val ByteArrayCodec: JsonValueCodec[Array[Byte]] = new JsonValueCodec[Array[Byte]]:
    def nullValue: Array[Byte] = null
    def decodeValue(in: JsonReader, default: Array[Byte]): Array[Byte] = in.readBase64AsBytes(default)
    def encodeValue(x: Array[Byte], out: JsonWriter): Unit =
      if (x != null) out.writeBase64Val(x, true)
      else out.writeNull()

/** The codec of a union of JSON primitives, such as `String | Int` or `UUID | LocalDate | Status`.
  * A value is read as the first branch, in the order given, that starts with its JSON token
  * and reads it whole: the generator lists the branches that accept few values first (a UUID,
  * a date-time, a date, an enum case, an Int, a Long), so "2024-01-02" is a LocalDate before
  * it is a String, and 3 an Int before it is a Double. A value is written by its branch's type.
  */
object PrimitiveUnionCodec:
  /** One branch: the first characters of its JSON values, and how it reads and writes them.
    * A value it reads as a last resort (an enum's unknown case) is kept only when no later
    * branch reads the JSON.
    */
  final class Branch(val name: String, val tokens: String, val accepts: Any => Boolean,
                     val read: JsonReader => Any, val write: (Any, JsonWriter) => Unit,
                     val lastResort: Any => Boolean = _ => false)

  val stringToken = "\""
  val numberToken = "-0123456789"

  private def of[A](name: String, tokens: String)(accepts: Any => Boolean)(read: JsonReader => A, write: (A, JsonWriter) => Unit): Branch =
    Branch(name, tokens, accepts, read, (x, out) => write(x.asInstanceOf[A], out))

  val string: Branch  = of[String]("String", stringToken)(_.isInstanceOf[String])(_.readString(null), (x, out) => out.writeVal(x))
  val boolean: Branch = of[Boolean]("Boolean", "tf")(_.isInstanceOf[Boolean])(_.readBoolean(), (x, out) => out.writeVal(x))
  val int: Branch     = of[Int]("Int", numberToken)(_.isInstanceOf[Int])(_.readInt(), (x, out) => out.writeVal(x))
  val long: Branch    = of[Long]("Long", numberToken)(_.isInstanceOf[Long])(_.readLong(), (x, out) => out.writeVal(x))
  val float: Branch   = of[Float]("Float", numberToken)(_.isInstanceOf[Float])(_.readFloat(), (x, out) => out.writeVal(x))
  val double: Branch  = of[Double]("Double", numberToken)(_.isInstanceOf[Double])(_.readDouble(), (x, out) => out.writeVal(x))
  val bigDecimal: Branch = of[BigDecimal]("BigDecimal", numberToken)(_.isInstanceOf[BigDecimal])(
    _.readBigDecimal(null), (x, out) => out.writeVal(x))
  val uuid: Branch = of[java.util.UUID]("UUID", stringToken)(_.isInstanceOf[java.util.UUID])(
    _.readUUID(null), (x, out) => out.writeVal(x))
  val localDate: Branch = of[java.time.LocalDate]("LocalDate", stringToken)(_.isInstanceOf[java.time.LocalDate])(
    _.readLocalDate(null), (x, out) => out.writeVal(x))
  val offsetDateTime: Branch = of[OffsetDateTime]("OffsetDateTime", stringToken)(_.isInstanceOf[OffsetDateTime])(
    _.readOffsetDateTime(null), (x, out) => out.writeVal(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(x)))
  val uri: Branch = of[URI]("URI", stringToken)(_.isInstanceOf[URI])(
    in =>
      val s = in.readString(null)
      try new URI(s) catch case e: URISyntaxException => in.decodeError(s"Invalid URI syntax: ${e.getMessage}"),
    (x, out) => out.writeVal(x.toString))

  /** An enum, read and written by its own codec: its JSON values are strings or numbers. With
    * enumUnknownDefaultCase it reads any value, as its unknown case: that is the last resort.
    */
  def enumOf[A](name: String, tokens: String)(using codec: JsonValueCodec[A], tag: scala.reflect.ClassTag[A]): Branch =
    Branch(name, tokens, tag.runtimeClass.isInstance, in => codec.decodeValue(in, codec.nullValue),
      (x, out) => codec.encodeValue(x.asInstanceOf[A], out), _.toString == "unknown_default_open_api")

  def apply[T](branches: Branch*): JsonValueCodec[T] = new JsonValueCodec[T]:
    private def expected = branches.map(_.name).mkString(" | ")

    private val none = new Array[Branch](0)

    /** For each ASCII character, the branches whose JSON values can start with it, in order. */
    private val candidatesOf: Array[Array[Branch]] =
      Array.tabulate(128)(c => branches.filter(_.tokens.indexOf(c) >= 0).toArray)

    def nullValue: T = null.asInstanceOf[T]

    def decodeValue(in: JsonReader, default: T): T =
      val token = in.nextToken()
      in.rollbackToken()
      val candidates = if token >= 0 then candidatesOf(token) else none
      // each candidate reads from the same place; the last one's error is the answer, or the
      // last resort read before it
      def firstThatReads(i: Int, lastResort: Option[Any]): Any =
        if i == candidates.length then
          lastResort match
            case Some(value) =>
              // read already, and rolled back to try the others: pass over it again
              in.skip()
              value
            case None => in.decodeError(s"expected one of $expected")
        else
          val isLast = i == candidates.length - 1
          in.setMark()
          try
            val value = candidates(i).read(in)
            if !isLast && candidates(i).lastResort(value) then
              in.rollbackToMark()
              firstThatReads(i + 1, lastResort.orElse(Some(value)))
            else
              in.resetMark()
              value
          catch
            case e: JsonReaderException =>
              in.rollbackToMark()
              if isLast && lastResort.isEmpty then throw e
              firstThatReads(i + 1, lastResort)
      firstThatReads(0, None).asInstanceOf[T]

    def encodeValue(x: T, out: JsonWriter): Unit = (x: Any) match
      case null => out.writeNull()
      case value =>
        branches.find(_.accepts(value)) match
          case Some(b) => b.write(value, out)
          case None    => out.encodeError(s"$value is not one of $expected")
