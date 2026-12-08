package org.openapitools.client

import java.net.URLDecoder
import java.nio.charset.StandardCharsets.UTF_8

/** The request as the echo server saw it: it sends the raw HTTP request back. */
final case class Echo(method: String, path: String, headers: Map[String, String], body: String):
  import Echo.decode

  /** The query string, split on `&` and `=`, each part percent-decoded. */
  def query: Seq[(String, String)] =
    path.split("\\?", 2).lift(1).toSeq.flatMap(_.split("&")).map { kv =>
      kv.split("=", 2) match
        case Array(k, v) => decode(k) -> decode(v)
        case Array(k)    => decode(k) -> ""
    }

  /** The raw (still encoded) value of one query parameter. */
  def rawQueryValue(name: String): Option[String] =
    path.split("\\?", 2).lift(1).toSeq.flatMap(_.split("&")).collectFirst {
      case kv if decode(kv.takeWhile(_ != '=')) == name => kv.dropWhile(_ != '=').drop(1)
    }

  /** An application/x-www-form-urlencoded body, decoded. */
  def form: Seq[(String, String)] =
    body.trim.split("&").toSeq.filter(_.nonEmpty).map { kv =>
      kv.split("=", 2) match
        case Array(k, v) => decode(k) -> decode(v)
        case Array(k)    => decode(k) -> ""
    }

  def header(name: String): Option[String] = headers.get(name.toLowerCase)

object Echo:
  def decode(s: String): String = URLDecoder.decode(s, UTF_8)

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
