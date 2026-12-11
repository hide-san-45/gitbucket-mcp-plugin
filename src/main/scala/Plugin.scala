import gitbucket.core.plugin.{Plugin => GitBucketPlugin, PluginRegistry}
import gitbucket.core.service.SystemSettingsService.SystemSettings
import io.github.gitbucket.solidbase.model.Version
import com.newsrx.mcpplugin.PluginVersion
import javax.servlet.ServletContext

class Plugin extends GitBucketPlugin {
  override val pluginId    = "mcp-plugin"
  override val pluginName  = "MCP Plugin"
  override val description = "MCP (Model Context Protocol) server for GitBucket"
  private val solidbaseVersionHistory = Seq("0.1.0", "0.1.1", "0.1.2")
  override val versions =
    (solidbaseVersionHistory :+ PluginVersion.value).distinct.map(version => new Version(version))

  override def controllers(
    registry: PluginRegistry,
    context: ServletContext,
    settings: SystemSettings
  ): Seq[(String, com.newsrx.mcpplugin.MCPController)] =
    Seq("/*" -> new com.newsrx.mcpplugin.MCPController())
}
