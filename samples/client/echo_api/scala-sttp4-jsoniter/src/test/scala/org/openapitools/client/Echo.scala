package org.openapitools.client

import java.net.URLDecoder
import java.nio.charset.StandardCharsets.UTF_8

/** The request as the echo server saw it: it sends the raw HTTP request back. */
final case class Echo(method: String, path: String, headers: Map[String, String], body: String):
  import Echo.{formDecode, percentDecode}

  /** The query string, split on `&` and `=`, each part percent-decoded: a `+` stays a `+`,
    * so a client that sent `+` for a space fails the test.
    */
  def query: Seq[(String, String)] =
    path.split("\\?", 2).lift(1).toSeq.flatMap(_.split("&")).map { kv =>
      kv.split("=", 2) match
        case Array(k, v) => percentDecode(k) -> percentDecode(v)
        case Array(k)    => percentDecode(k) -> ""
    }

  /** The raw (still encoded) value of one query parameter. */
  def rawQueryValue(name: String): Option[String] =
    path.split("\\?", 2).lift(1).toSeq.flatMap(_.split("&")).collectFirst {
      case kv if percentDecode(kv.takeWhile(_ != '=')) == name => kv.dropWhile(_ != '=').drop(1)
    }

  /** An application/x-www-form-urlencoded body, form-decoded: there `+` is a space. */
  def form: Seq[(String, String)] =
    body.trim.split("&").toSeq.filter(_.nonEmpty).map { kv =>
      kv.split("=", 2) match
        case Array(k, v) => formDecode(k) -> formDecode(v)
        case Array(k)    => formDecode(k) -> ""
    }

  def header(name: String): Option[String] = headers.get(name.toLowerCase)

object Echo:
  /** RFC 3986 percent-decoding, as for a URL's query: only `%XX` is decoded. */
  def percentDecode(s: String): String = URLDecoder.decode(s.replace("+", "%2B"), UTF_8)

  /** application/x-www-form-urlencoded decoding: `%XX`, and `+` as a space. */
  def formDecode(s: String): String = URLDecoder.decode(s, UTF_8)

  def parse(raw: String): Echo =
    val lines        = raw.split("\r?\n", -1).toList
    val first        = lines.head.split(" ")
    val (head, rest) = lines.tail.span(_.nonEmpty)
    val headers = head.flatMap { line =>
      line.split(": ", 2) match
        case Array(k, v) => Some(k.toLowerCase -> v)
        case _           => None
    }.toMap
    Echo(first(0), first(1), headers, rest.drop(1).mkString("\n"))
