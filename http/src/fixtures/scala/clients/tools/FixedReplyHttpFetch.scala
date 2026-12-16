package clients.tools

import tools.{HttpFetch, HttpReply}

/** An `HttpFetch` that answers every GET and POST, through every member, with the one `reply`: its body for the String
 *  members and the whole reply (content type, headers, final URL) for `getReply` and `postReply`. [[ConstantHttpFetch]]'s
 *  twin for a subject that reads what the reply says about itself (a JSON read told by its content type that it was a page). */
class FixedReplyHttpFetch(reply: HttpReply) extends HttpFetch {
  override def get(url: String): String = reply.body
  override def post(url: String, body: String, contentType: String): String = reply.body
  override def getReply(url: String, headers: Map[String, String]): HttpReply = reply
  override def postReply(url: String, body: String, contentType: String): HttpReply = reply
}
