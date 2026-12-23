package com.newsrx.mcpplugin.mcp

import com.fasterxml.jackson.databind.ObjectMapper
import org.junit.runner.RunWith
import org.scalatestplus.junit.JUnitRunner
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

@RunWith(classOf[JUnitRunner])
class MCPProtocolSpec extends AnyFunSuite with Matchers {
  private val mapper = new ObjectMapper()

  test("negotiates a supported protocol version") {
    val params = mapper.readTree("""{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Right("2025-03-26")
  }

  test("uses the latest supported version for an unsupported request") {
    val params = mapper.readTree("""{"protocolVersion":"2023-01-01","capabilities":{},"clientInfo":{"name":"test","version":"1"}}""")
    MCPProtocol.negotiate(Some(params)) shouldBe Right("2025-03-26")
  }

  test("rejects missing params") {
    MCPProtocol.negotiate(None).isLeft shouldBe true
  }
}
