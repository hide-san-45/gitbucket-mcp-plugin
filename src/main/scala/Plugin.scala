import gitbucket.core.plugin.{Plugin => GitBucketPlugin, PluginRegistry}
import gitbucket.core.service.SystemSettingsService.SystemSettings
import io.github.gitbucket.solidbase.model.Version
import com.newsrx.mcpplugin.PluginVersion
import javax.servlet.ServletContext

class Plugin extends GitBucketPlugin {
  override val pluginId    = "mcp-plugin"
  override val pluginName  = "MCP Plugin"
  override val description = "MCP (Model Context Protocol) server for GitBucket"
  override val versions    = List(new Version(PluginVersion.value))

  override def controllers(
    registry: PluginRegistry,
    context: ServletContext,
    settings: SystemSettings
  ): Seq[(String, com.newsrx.mcpplugin.MCPController)] =
    Seq("/*" -> new com.newsrx.mcpplugin.MCPController())
}
