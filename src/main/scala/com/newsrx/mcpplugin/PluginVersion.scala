package com.newsrx.mcpplugin

import java.util.Properties
import scala.util.Using

object PluginVersion {
  val value: String = {
    val stream = Option(getClass.getClassLoader.getResourceAsStream("plugin-version.properties"))
      .getOrElse(throw new IllegalStateException("plugin-version.properties is missing"))
    val properties = new Properties()
    Using.resource(stream)(input => properties.load(input))
    Option(properties.getProperty("plugin.version"))
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse(throw new IllegalStateException("plugin.version is missing from plugin-version.properties"))
  }
}
