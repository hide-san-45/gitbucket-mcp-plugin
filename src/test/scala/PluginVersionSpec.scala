import com.newsrx.mcpplugin.PluginVersion
import io.github.gitbucket.solidbase.Solidbase
import io.github.gitbucket.solidbase.manager.VersionManager
import io.github.gitbucket.solidbase.model.Module
import org.junit.runner.RunWith
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.junit.JUnitRunner

import java.util.HashMap
import scala.collection.mutable.ArrayBuffer

@RunWith(classOf[JUnitRunner])
class PluginVersionSpec extends AnyFunSuite with Matchers {
  test("GitBucket and MCP report the configured Gradle version") {
    val configuredVersion = System.getProperty("configuredPluginVersion")
    configuredVersion should not be null

    val pluginVersions = new Plugin().versions.map(_.getVersion)
    pluginVersions shouldBe Seq("0.1.0", "0.1.1", "0.1.2", configuredVersion).distinct
    pluginVersions.last shouldBe configuredVersion
    PluginVersion.value shouldBe configuredVersion
  }

  test("Solidbase upgrades the recorded 0.1.0 version to the configured build version") {
    val pluginVersions = new Plugin().versions
    val updatedVersions = ArrayBuffer.empty[String]
    var currentVersion: String = "0.1.0"
    val versionManager = new VersionManager {
      override def initialize(): Unit = ()
      override def getCurrentVersion(moduleId: String): String = currentVersion
      override def updateVersion(moduleId: String, version: String): Unit = {
        currentVersion = version
        updatedVersions += version
      }
    }

    new Solidbase().migrate(
      versionManager,
      new HashMap[String, Object](),
      new Module("mcp-plugin", pluginVersions: _*)
    )

    currentVersion shouldBe PluginVersion.value
    updatedVersions shouldBe pluginVersions.drop(1).map(_.getVersion)
  }
}
