package com.newsrx.mcpplugin.mcp

import com.fasterxml.jackson.databind.JsonNode

object MCPProtocol {
  val SupportedVersions: Seq[String] = Seq("2025-03-26", "2024-11-05")
  val LatestVersion: String = SupportedVersions.head

  def negotiate(params: Option[JsonNode]): Either[String, String] = {
    params match {
      case None => Left("missing initialize params")
      case Some(paramsNode) if !paramsNode.isObject => Left("initialize params must be an object")
      case Some(paramsNode) =>
        val versionNode = paramsNode.get("protocolVersion")
        if (versionNode == null) Left("missing 'protocolVersion'")
        else if (!versionNode.isTextual || versionNode.asText().isEmpty)
          Left("invalid 'protocolVersion'")
        else {
          val requested = versionNode.asText()
          if (SupportedVersions.contains(requested)) Right(requested)
          else Right(LatestVersion)
        }
    }
  }
}
