package com.newsrx.mcpplugin.mcp

import org.junit.runner.RunWith
import org.scalatestplus.junit.JUnitRunner
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.BeforeAndAfterEach
import org.scalatest.matchers.should.Matchers

@RunWith(classOf[JUnitRunner])
class MCPSessionManagerSpec extends AnyFunSuite with Matchers with BeforeAndAfterEach {
  override protected def beforeEach(): Unit = MCPSessionManager.clear()

  test("creates unique cryptographically random-looking session identifiers") {
    val first = MCPSessionManager.create("root", "2025-03-26", 1000L)
    val second = MCPSessionManager.create("root", "2025-03-26", 1000L)

    first should not equal second
    first should fullyMatch regex "[0-9a-f]{64}"
    second should fullyMatch regex "[0-9a-f]{64}"
  }

  test("isolates sessions between owners") {
    val id = MCPSessionManager.create("root", "2025-03-26", 1000L)

    MCPSessionManager.get(id, "root", 1001L).isDefined shouldBe true
    MCPSessionManager.get(id, "other", 1001L).isDefined shouldBe false
  }

  test("expires sessions after the inactivity timeout") {
    val id = MCPSessionManager.create("root", "2025-03-26", 1000L)

    MCPSessionManager.get(id, "root", 1000L + MCPSessionManager.SessionTimeoutMillis).isDefined shouldBe false
  }

  test("terminates a session and prevents reuse") {
    val id = MCPSessionManager.create("root", "2025-03-26", 1000L)

    MCPSessionManager.terminate(id, "root") shouldBe true
    MCPSessionManager.get(id, "root", 1001L).isDefined shouldBe false
    MCPSessionManager.terminate(id, "root") shouldBe false
  }

  test("terminating one session leaves other sessions intact") {
    val first = MCPSessionManager.create("root", "2025-03-26", 1000L)
    val second = MCPSessionManager.create("root", "2025-03-26", 1000L)

    MCPSessionManager.terminate(first, "root") shouldBe true
    MCPSessionManager.get(first, "root", 1001L).isDefined shouldBe false
    MCPSessionManager.get(second, "root", 1001L).isDefined shouldBe true
  }
}
