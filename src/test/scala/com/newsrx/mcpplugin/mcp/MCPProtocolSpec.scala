package com.newsrx.mcpplugin.mcp

import com.fasterxml.jackson.databind.ObjectMapper
import org.junit.runner.RunWith
import org.scalatestplus.junit.JUnitRunner
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

@RunWith(classOf[JUnitRunner])
class MCPProtocolSpec extends AnyFunSuite with Matchers {
  private val mapper = new ObjectMapper()

  test("negotiates a supported 2025 protocol version") {
    val params = mapper.readTree("""{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Right("2025-03-26")
  }

  test("negotiates a supported 2024 protocol version") {
    val params = mapper.readTree("""{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Right("2024-11-05")
  }

  test("uses the latest supported version for an unsupported request") {
    val params = mapper.readTree("""{"protocolVersion":"2023-01-01","capabilities":{},"clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Right("2025-03-26")
  }

  test("rejects missing params") {
    MCPProtocol.negotiate(None).isLeft shouldBe true
  }

  test("rejects missing protocolVersion") {
    val params = mapper.readTree("""{"capabilities":{}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("missing 'protocolVersion'")
  }

  test("rejects non-string protocolVersion") {
    val params = mapper.readTree("""{"protocolVersion":20250326}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("invalid 'protocolVersion'")
  }

  test("rejects missing capabilities") {
    val params = mapper.readTree("""{"protocolVersion":"2025-03-26","clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("missing 'capabilities'")
  }

  test("rejects missing clientInfo") {
    val params = mapper.readTree("""{"protocolVersion":"2025-03-26","capabilities":{}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("missing 'clientInfo'")
  }

  test("rejects invalid clientInfo fields") {
    val params = mapper.readTree("""{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("invalid 'clientInfo.name'")
  }

  test("rejects non-object params") {
    val params = mapper.readTree("""["2025-03-26"]""")
    MCPProtocol.negotiate(Some(params)) shouldBe Left("initialize params must be an object")
  }
}
