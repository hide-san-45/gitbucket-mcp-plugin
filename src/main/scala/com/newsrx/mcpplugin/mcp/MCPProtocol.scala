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
        val protocolVersionNode = paramsNode.get("protocolVersion")
        if (protocolVersionNode == null) Left("missing 'protocolVersion'")
        else if (!protocolVersionNode.isTextual || protocolVersionNode.asText().isEmpty)
          Left("invalid 'protocolVersion'")
        else {
          val capabilitiesNode = paramsNode.get("capabilities")
          if (capabilitiesNode == null) Left("missing 'capabilities'")
          else if (!capabilitiesNode.isObject) Left("invalid 'capabilities'")
          else {
            val clientInfoNode = paramsNode.get("clientInfo")
            if (clientInfoNode == null) Left("missing 'clientInfo'")
            else if (!clientInfoNode.isObject) Left("invalid 'clientInfo'")
            else {
              val nameNode = clientInfoNode.get("name")
              val versionNode = clientInfoNode.get("version")
              if (nameNode == null || !nameNode.isTextual || nameNode.asText().isEmpty)
                Left("invalid 'clientInfo.name'")
              else if (versionNode == null || !versionNode.isTextual || versionNode.asText().isEmpty)
                Left("invalid 'clientInfo.version'")
              else {
                val requested = protocolVersionNode.asText()
                if (SupportedVersions.contains(requested)) Right(requested)
                else Right(LatestVersion)
              }
            }
          }
        }
    }
  }
}
