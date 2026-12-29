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
  * A value is read as the first member, in the order given, that starts with its JSON token
  * and reads it whole: the generator lists the members that accept few values first (a UUID,
  * a date-time, a date, an enum case, an Int, a Long), so "2024-01-02" is a LocalDate before
  * it is a String, and 3 an Int before it is a Double. A value is written by its member's type.
  */
object PrimitiveUnionCodec:
  /** One member: the first characters of its JSON values, and how it reads and writes them.
    * A value it reads as a last resort (an enum's unknown case) is kept only when no later
    * member reads the JSON.
    */
  final class Member(val name: String, val firstChars: String, val accepts: Any => Boolean,
                     val read: JsonReader => Any, val write: (Any, JsonWriter) => Unit,
                     val lastResort: Any => Boolean = _ => false)

  val stringStart = "\""
  val numberStart = "-0123456789"

  // inline: isInstanceOf needs to know A
  private inline def of[A](name: String, firstChars: String)(read: JsonReader => A, write: (A, JsonWriter) => Unit): Member =
    Member(name, firstChars, _.isInstanceOf[A], read, (x, out) => write(x.asInstanceOf[A], out))

  val string: Member  = of[String]("String", stringStart)(_.readString(null), (x, out) => out.writeVal(x))
  val boolean: Member = of[Boolean]("Boolean", "tf")(_.readBoolean(), (x, out) => out.writeVal(x))
  val int: Member     = of[Int]("Int", numberStart)(_.readInt(), (x, out) => out.writeVal(x))
  val long: Member    = of[Long]("Long", numberStart)(_.readLong(), (x, out) => out.writeVal(x))
  val float: Member   = of[Float]("Float", numberStart)(_.readFloat(), (x, out) => out.writeVal(x))
  val double: Member  = of[Double]("Double", numberStart)(_.readDouble(), (x, out) => out.writeVal(x))
  val bigDecimal: Member = of[BigDecimal]("BigDecimal", numberStart)(
    _.readBigDecimal(null), (x, out) => out.writeVal(x))
  val uuid: Member = of[java.util.UUID]("UUID", stringStart)(
    _.readUUID(null), (x, out) => out.writeVal(x))
  val localDate: Member = of[java.time.LocalDate]("LocalDate", stringStart)(
    _.readLocalDate(null), (x, out) => out.writeVal(x))
  val offsetDateTime: Member = of[OffsetDateTime]("OffsetDateTime", stringStart)(
    _.readOffsetDateTime(null), (x, out) => out.writeVal(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(x)))
  val uri: Member = of[URI]("URI", stringStart)(
    in =>
      val s = in.readString(null)
      try new URI(s) catch case e: URISyntaxException => in.decodeError(s"Invalid URI syntax: ${e.getMessage}"),
    (x, out) => out.writeVal(x.toString))

  /** An enum, read and written by its own codec: its JSON values are strings or numbers. With
    * enumUnknownDefaultCase it reads any value, as its unknown case: that is the last resort.
    */
  def enumOf[A](name: String, firstChars: String)(using codec: JsonValueCodec[A], tag: scala.reflect.ClassTag[A]): Member =
    Member(name, firstChars, tag.runtimeClass.isInstance, in => codec.decodeValue(in, codec.nullValue),
      (x, out) => codec.encodeValue(x.asInstanceOf[A], out), _.toString == "unknown_default_open_api")

  def apply[T](members: Member*): JsonValueCodec[T] = new JsonValueCodec[T]:
    private def expected = members.map(_.name).mkString(" | ")

    private val noMembers = new Array[Member](0)

    /** For each ASCII character, the members whose JSON values can start with it, in order. */
    private val candidatesOf: Array[Array[Member]] =
      Array.tabulate(128)(c => members.filter(_.firstChars.indexOf(c) >= 0).toArray)

    def nullValue: T = null.asInstanceOf[T]

    def decodeValue(in: JsonReader, default: T): T =
      val token = in.nextToken()
      in.rollbackToken()
      val candidates = if token >= 0 then candidatesOf(token) else noMembers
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
      // a reader has one mark: an only candidate needs none, and may set one for a union inside it
      (if candidates.length == 1 then candidates(0).read(in) else firstThatReads(0, None)).asInstanceOf[T]

    def encodeValue(x: T, out: JsonWriter): Unit = (x: Any) match
      case null => out.writeNull()
      case value =>
        members.find(_.accepts(value)) match
          case Some(member) => member.write(value, out)
          case None         => out.encodeError(s"$value is not one of $expected")

/** The codec of a union with objects, arrays or maps, such as `Cat | Dog` or `String | Seq[String]`.
  * A value that is not a JSON object is read by `values`, as a union of primitives is, where an
  * array is the member that starts with `[`. The member of an object is:
  *
  *  1. the one its discriminator names; a value that names none is an error, not a guess;
  *  2. without one, of those whose required fields are all there, the one with the most fields in
  *     the JSON, the first listed if several have as many. If it does not read the object, as a
  *     field has another type, the next one is tried;
  *  3. if there is none, the map or free-form object in `values`.
  *
  * Fields the chosen member does not have are ignored, as everywhere else. So of an object that is
  * several members of an anyOf at once, the fields of one are read.
  */
object ObjectUnionCodec:
  /** An array, read whole by its own codec: the only member of a union that starts with `[`. */
  def array[A](name: String, codec: => JsonValueCodec[A]): PrimitiveUnionCodec.Member =
    container(name, "[", { case _: scala.collection.Map[?, ?] => false; case x => x.isInstanceOf[Iterable[?]] }, codec)

  /** A map: in a union with objects, the member of a JSON object that is none of them. */
  def map[A](name: String, codec: => JsonValueCodec[A]): PrimitiveUnionCodec.Member =
    container(name, "{", _.isInstanceOf[scala.collection.Map[?, ?]], codec)

  /** An object with no known fields, as any JSON. */
  val jsonObject: PrimitiveUnionCodec.Member = container("Json", "{", _.isInstanceOf[io.circe.Json],
    com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec.jsonC3c)

  // by name: the codec of an item can be the codec of the union that has the array
  private def container[A](name: String, firstChars: String, accepts: Any => Boolean, makeCodec: => JsonValueCodec[A]): PrimitiveUnionCodec.Member =
    lazy val codec = makeCodec
    PrimitiveUnionCodec.Member(name, firstChars, accepts, in => codec.decodeValue(in, codec.nullValue), (x, out) => codec.encodeValue(x.asInstanceOf[A], out))

  /** A property whose value names the member, with the member's name for each value. */
  final case class Discriminator(property: String, memberOf: Map[String, String])

  /** An object member. `undeclaredTag` is a discriminator, with its value, that the member's schema
    * does not declare: the class has no field for it, so the codec writes it.
    */
  final class ObjectMember(val name: String, val required: Seq[String], val optional: Seq[String],
                           val undeclaredTag: Option[(String, String)], val accepts: Any => Boolean, makeCodec: => JsonValueCodec[Any]):
    // by name: a model can have a field of the union it is a member of
    lazy val codec: JsonValueCodec[Any] = makeCodec

  def objectOf[A](name: String, codec: => JsonValueCodec[A], required: Seq[String], optional: Seq[String],
      undeclaredTag: Option[(String, String)] = None)(using tag: scala.reflect.ClassTag[A]): ObjectMember =
    ObjectMember(name, required, optional, undeclaredTag, tag.runtimeClass.isInstance, codec.asInstanceOf[JsonValueCodec[Any]])

  def apply[T](discriminators: Seq[Discriminator], objects: Seq[ObjectMember], values: Seq[PrimitiveUnionCodec.Member]): JsonValueCodec[T] =
    new JsonValueCodec[T]:
      private val expected     = (objects.map(_.name) ++ values.map(_.name)).mkString(" | ")
      private val valuesCodec  = PrimitiveUnionCodec[Any](values*)
      // a member for an object of no fixed fields: a map or a free-form object
      private val hasAnyObject = values.exists(_.firstChars == "{")
      private val byName          = objects.map(o => o.name -> o).toMap
      private val discriminatorOf = discriminators.map(d => d.property -> d).toMap

      def nullValue: T = null.asInstanceOf[T]

      def decodeValue(in: JsonReader, default: T): T =
        val token = in.nextToken()
        if (token != '{' || objects.isEmpty) && !values.exists(_.firstChars.indexOf(token) >= 0) then in.decodeError(s"expected one of $expected")
        in.rollbackToken()
        (if token == '{' && objects.nonEmpty then decodeObject(in) else valuesCodec.decodeValue(in, null)).asInstanceOf[T]

      private def decodeObject(in: JsonReader): Any =
        // the fields are looked at first, then the object is read from its start
        in.setMark()
        val keys    = collection.mutable.HashSet.empty[String]
        var member  = Option.empty[ObjectMember]
        var unknown = Option.empty[String]
        in.nextToken()
        if !in.isNextToken('}') then
          in.rollbackToken()
          var more = true
          while more do
            val key = in.readKeyAsString()
            keys += key
            discriminatorOf.get(key) match
              case Some(discriminator) if in.isNextToken('"') =>
                in.rollbackToken()
                val value = in.readString(null)
                member = discriminator.memberOf.get(value).flatMap(byName.get)
                // a discriminator of only some of the members says nothing of the others
                if member.isEmpty && objects.forall(o => discriminator.memberOf.values.exists(_ == o.name)) then
                  unknown = Some(s"$key \"$value\" is none of ${discriminator.memberOf.keys.mkString(", ")}")
              case Some(_) =>
                in.rollbackToken()
                in.skip()
              case None => in.skip()
            more = member.isEmpty && in.isNextToken(',')
        in.rollbackToMark()
        member match
          case Some(found)                                => read(found, in)
          case None if unknown.isDefined && !hasAnyObject => in.decodeError(unknown.get)
          case None if unknown.isDefined                  => valuesCodec.decodeValue(in, null)
          case None                                       => decodeByFields(in, keys)

      private def decodeByFields(in: JsonReader, keys: collection.Set[String]): Any =
        def fieldsPresent(member: ObjectMember) = member.required.count(keys) + member.optional.count(keys)
        // sortBy is stable: as many fields, the first listed
        val candidates = objects.filter(_.required.forall(keys)).sortBy(-fieldsPresent(_))
        if candidates.isEmpty then
          if hasAnyObject then valuesCodec.decodeValue(in, null)
          else
            in.decodeError(s"expected one of $expected, but " + objects
              .map(member => s"${member.name} requires ${member.required.filterNot(keys).mkString(", ")}").mkString("; "))
        else if candidates.sizeIs == 1 && !hasAnyObject then read(candidates.head, in)
        else
          // each from a copy: a reader has one mark, which a union inside the member needs
          val json  = in.readRawValAsBytes()
          var error = null: JsonReaderException
          def attempt(codec: JsonValueCodec[Any]): Option[Any] =
            // reentrant: the plain readFromArray would reuse this thread's reader, which is `in`
            try Some(readFromArrayReentrant(json)(using codec))
            catch case e: JsonReaderException =>
              if error == null then error = e
              None
          candidates.iterator.map(member => attempt(member.codec)).collectFirst { case Some(value) => value }
            .orElse(if hasAnyObject then attempt(valuesCodec) else None)
            .getOrElse(in.decodeError(s"expected one of $expected, but ${candidates.head.name}: ${error.getMessage.takeWhile(_ != '\n').replaceFirst(", offset: .*", "")}"))

      private def read(member: ObjectMember, in: JsonReader): Any = member.codec.decodeValue(in, member.codec.nullValue)

      def encodeValue(x: T, out: JsonWriter): Unit = (x: Any) match
        case null  => out.writeNull()
        case value =>
          objects.find(_.accepts(value)) match
            case Some(member) =>
              member.undeclaredTag match
                case None => member.codec.encodeValue(value, out)
                case Some((property, tag)) =>
                  val json = writeToArrayReentrant(value)(using member.codec)
                  val tagJson = s"{\"${escaped(property)}\":\"${escaped(tag)}\"" + (if json.length == 2 then "" else ",")
                  out.writeRawVal(tagJson.getBytes(java.nio.charset.StandardCharsets.UTF_8) ++ json.drop(1))
            case None => valuesCodec.encodeValue(value, out)

  private def escaped(s: String): String = s.replace("\\", "\\\\").replace("\"", "\\\"")
