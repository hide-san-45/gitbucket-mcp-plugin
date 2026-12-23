package com.newsrx.mcpplugin.mcp

import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}
import com.fasterxml.jackson.databind.node.{NullNode, ObjectNode}

/** Minimal JSON-RPC 2.0 over HTTP (MCP Streamable HTTP transport). */
object JsonRpc {

  // Standard JSON-RPC error codes
  val ParseError: Int     = -32700
  val InvalidRequest: Int = -32600
  val MethodNotFound: Int = -32601
  val InvalidParams: Int  = -32602
  val InternalError: Int  = -32603

  // MCP-specific error code range
  val McpError: Int = -32000

  case class Request(
    method: String,
    params: Option[JsonNode],
    id: Option[JsonNode],
    isNotification: Boolean
  )

  /** Parse a JSON-RPC request body. Returns Left(errorMessage) on failure. */
  def parseRequest(mapper: ObjectMapper, body: String): Either[String, Request] =
    try {
      val node = mapper.readTree(body)
      if (!node.isObject) return Left("request must be a JSON object")
      val jsonrpc = node.path("jsonrpc").asText("")
      if (jsonrpc != "2.0") return Left(s"unsupported jsonrpc version: $jsonrpc")
      val methodNode = node.get("method")
      if (methodNode == null || !methodNode.isTextual) return Left("missing or invalid 'method'")
      val method = methodNode.asText()
      if (method.isEmpty) return Left("missing or empty 'method'")
      if (node.has("id")) {
        val id = node.get("id")
        if (!id.isNull && !id.isTextual && !id.isIntegralNumber && !id.isFloatingPointNumber)
          return Left("invalid 'id'")
      }
      if (node.has("params")) {
        val params = node.get("params")
        if (params == null || params.isNull || (!params.isObject && !params.isArray))
          return Left("invalid 'params'")
      }
      val params = Option(node.get("params")).filterNot(_.isNull)
      val isNotification = !node.has("id")
      val id = if (isNotification) None else Option(node.get("id"))
      Right(Request(method, params, id, isNotification))
    } catch {
      case e: Exception => Left(e.getMessage)
    }

  def isValidJson(mapper: ObjectMapper, body: String): Boolean =
    try {
      mapper.readTree(body) != null
    } catch {
      case _: Exception => false
    }

  def successResponse(mapper: ObjectMapper, id: Option[JsonNode], result: JsonNode): String = {
    val resp = mapper.createObjectNode()
    resp.put("jsonrpc", "2.0")
    resp.set[ObjectNode]("result", result)
    id match {
      case Some(i) => resp.set[ObjectNode]("id", i)
      case None    => resp.set[ObjectNode]("id", NullNode.getInstance())
    }
    mapper.writeValueAsString(resp)
  }

  def errorResponse(
    mapper: ObjectMapper,
    id: Option[JsonNode],
    code: Int,
    message: String,
    data: Option[String] = None
  ): String = {
    val resp  = mapper.createObjectNode()
    resp.put("jsonrpc", "2.0")
    val error = mapper.createObjectNode()
    error.put("code", code)
    error.put("message", message)
    data.foreach(d => error.put("data", d))
    resp.set[ObjectNode]("error", error)
    id match {
      case Some(i) => resp.set[ObjectNode]("id", i)
      case None    => resp.set[ObjectNode]("id", NullNode.getInstance())
    }
    mapper.writeValueAsString(resp)
  }
}
