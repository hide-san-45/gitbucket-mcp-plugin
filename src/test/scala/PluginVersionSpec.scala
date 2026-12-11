import com.newsrx.mcpplugin.PluginVersion
import org.junit.runner.RunWith
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.junit.JUnitRunner

@RunWith(classOf[JUnitRunner])
class PluginVersionSpec extends AnyFunSuite with Matchers {
  test("GitBucket and MCP report the configured Gradle version") {
    val configuredVersion = System.getProperty("configuredPluginVersion")
    configuredVersion should not be null

    new Plugin().versions.last.getVersion shouldBe configuredVersion
    PluginVersion.value shouldBe configuredVersion
  }
}
