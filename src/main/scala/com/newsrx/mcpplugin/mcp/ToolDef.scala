package com.newsrx.mcpplugin.mcp

import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}
import com.fasterxml.jackson.databind.node.ObjectNode
import gitbucket.core.model.Account
import javax.servlet.http.HttpServletRequest

final class ToolAuthorizationException(message: String) extends RuntimeException(message)

/** A single MCP tool. */
trait ToolDef {
  def name: String
  def description: String

  /** JSON Schema for the `arguments` object. */
  def inputSchema(mapper: ObjectMapper): ObjectNode

  /**
   * Execute the tool.
   * @param args  the `arguments` node from the tools/call request
   * @param account authenticated GitBucket account
   * @param request current HTTP request (gives access to DB session via TransactionFilter)
   * @return result node placed under `content[0].text` in the MCP response
   */
  def execute(args: JsonNode, account: Account, request: HttpServletRequest, mapper: ObjectMapper): JsonNode

  // ── Schema helpers ────────────────────────────────────────────────────────

  /** Build a simple object schema with typed properties and required list. */
  def objectSchema(
    mapper: ObjectMapper,
    required: Seq[String],
    props: (String, ObjectNode)*
  ): ObjectNode = {
    val s = mapper.createObjectNode()
    s.put("type", "object")
    s.put("additionalProperties", false)
    val propsNode = mapper.createObjectNode()
    props.foreach { case (name, node) => propsNode.set[ObjectNode](name, node) }
    s.set[ObjectNode]("properties", propsNode)
    val reqArray = mapper.createArrayNode()
    required.foreach(reqArray.add)
    s.set[ObjectNode]("required", reqArray)
    s
  }

  def strNode(mapper: ObjectMapper, description: String): ObjectNode = {
    val n = mapper.createObjectNode()
    n.put("type", "string")
    n.put("description", description)
    n
  }

  def intNode(mapper: ObjectMapper, description: String): ObjectNode = {
    val n = mapper.createObjectNode()
    n.put("type", "integer")
    n.put("description", description)
    n
  }

  def boundedIntNode(mapper: ObjectMapper, description: String, minimum: Int, maximum: Int): ObjectNode = {
    val n = intNode(mapper, description)
    n.put("minimum", minimum)
    n.put("maximum", maximum)
    n
  }

  def positiveIntNode(mapper: ObjectMapper, description: String): ObjectNode =
    boundedIntNode(mapper, description, 1, Int.MaxValue)

  def boolNode(mapper: ObjectMapper, description: String): ObjectNode = {
    val n = mapper.createObjectNode()
    n.put("type", "boolean")
    n.put("description", description)
    n
  }

  def strEnum(mapper: ObjectMapper, description: String, values: String*): ObjectNode = {
    val n = mapper.createObjectNode()
    n.put("type", "string")
    n.put("description", description)
    val arr = mapper.createArrayNode()
    values.foreach(arr.add)
    n.set[ObjectNode]("enum", arr)
    n
  }

  // ── Argument accessors ────────────────────────────────────────────────────

  def str(args: JsonNode, key: String): String = {
    val value = Option(args).flatMap(a => Option(a.get(key))).getOrElse(
      throw new IllegalArgumentException(s"missing required argument: $key")
    )
    if (!value.isTextual) {
      throw new IllegalArgumentException(s"$key must be a string")
    }
    value.asText()
  }

  def strOpt(args: JsonNode, key: String): Option[String] =
    Option(args).flatMap(a => Option(a.get(key))) match {
      case None => None
      case Some(value) if value.isNull => throw new IllegalArgumentException(s"$key must be a string")
      case Some(value) if !value.isTextual => throw new IllegalArgumentException(s"$key must be a string")
      case Some(value) =>
        val text = value.asText()
        if (text.isEmpty) None else Some(text)
    }

  def int(args: JsonNode, key: String): Int = {
    val value = Option(args).flatMap(a => Option(a.get(key))).getOrElse(
      throw new IllegalArgumentException(s"missing or invalid argument: $key")
    )
    if (!value.isIntegralNumber || !value.canConvertToInt()) {
      throw new IllegalArgumentException(s"$key must be an integer")
    }
    val result = value.intValue()
    if (result < 0) {
      throw new IllegalArgumentException(s"$key must not be negative")
    }
    result
  }

  def positiveInt(args: JsonNode, key: String): Int = {
    val value = int(args, key)
    require(value > 0, s"$key must be positive")
    value
  }

  def intOpt(args: JsonNode, key: String, default: Int): Int =
    Option(args).flatMap(a => Option(a.get(key))) match {
      case None => default
      case Some(value) if value.isIntegralNumber && value.canConvertToInt() => value.intValue()
      case Some(_) => throw new IllegalArgumentException(s"$key must be an integer")
    }

  def bool(args: JsonNode, key: String, default: Boolean = false): Boolean =
    Option(args).flatMap(a => Option(a.get(key))) match {
      case None => default
      case Some(value) if value.isBoolean => value.booleanValue()
      case Some(_) => throw new IllegalArgumentException(s"$key must be a boolean")
    }

  /** Validate tool arguments exactly against the tool's JSON Schema. */
  def validateArguments(args: JsonNode, mapper: ObjectMapper): Unit = {
    if (args == null || !args.isObject) {
      throw new IllegalArgumentException("arguments must be an object")
    }

    val schema = inputSchema(mapper)
    val requiredNames = scala.collection.mutable.Set.empty[String]
    Option(schema.get("required")).filter(_.isArray).foreach { required =>
      (0 until required.size()).foreach(i => requiredNames += required.get(i).asText())
    }
    requiredNames.foreach { key =>
      if (!args.has(key) || args.get(key).isNull) {
        throw new IllegalArgumentException(s"missing required argument: $key")
      }
    }

    val properties = Option(schema.get("properties")).filter(_.isObject)
    val additionalProperties = Option(schema.get("additionalProperties"))
    val fields = args.fields()
    while (fields.hasNext) {
      val field = fields.next()
      val key = field.getKey
      val value = field.getValue
      val property = properties.flatMap(p => Option(p.get(key)))
      if (property.isEmpty) {
        additionalProperties match {
          case Some(additional) if additional.isObject =>
            validateProperty(key, value, additional)
          case Some(additional) if additional.isBoolean && !additional.booleanValue() =>
            throw new IllegalArgumentException(s"unsupported argument: $key")
          case None =>
            throw new IllegalArgumentException(s"unsupported argument: $key")
          case _ =>
        }
      } else {
        validateProperty(key, value, property.get)
      }
    }
  }

  private def validateProperty(key: String, value: JsonNode, property: JsonNode): Unit = {
    val typeName = Option(property.get("type")).map(_.asText()).getOrElse("")
    typeName match {
      case "string" if !value.isTextual =>
        throw new IllegalArgumentException(s"$key must be a string")
      case "integer" if !value.isIntegralNumber || !value.canConvertToInt() =>
        throw new IllegalArgumentException(s"$key must be an integer")
      case "boolean" if !value.isBoolean =>
        throw new IllegalArgumentException(s"$key must be a boolean")
      case "object" if !value.isObject =>
        throw new IllegalArgumentException(s"$key must be an object")
      case "array" if !value.isArray =>
        throw new IllegalArgumentException(s"$key must be an array")
      case "integer" =>
        val number = value.intValue()
        Option(property.get("minimum")).filter(_.isIntegralNumber).foreach { minimum =>
          if (number < minimum.intValue()) {
            throw new IllegalArgumentException(s"$key must be at least ${minimum.intValue()}")
          }
        }
        Option(property.get("maximum")).filter(_.isIntegralNumber).foreach { maximum =>
          if (number > maximum.intValue()) {
            throw new IllegalArgumentException(s"$key must be at most ${maximum.intValue()}")
          }
        }
      case "string" =>
        Option(property.get("enum")).filter(_.isArray).foreach { enumValues =>
          val allowed = (0 until enumValues.size).exists(i => enumValues.get(i).isTextual &&
            enumValues.get(i).asText() == value.asText())
          if (!allowed) throw new IllegalArgumentException(s"unsupported $key: ${value.asText()}")
        }
      case _ =>
    }

    if (typeName == "object" && property.has("additionalProperties") &&
        property.get("additionalProperties").isObject) {
      val itemSchema = property.get("additionalProperties")
      val entries = value.fields()
      while (entries.hasNext) {
        val entry = entries.next()
        validateProperty(s"$key.${entry.getKey}", entry.getValue, itemSchema)
      }
    }
  }

  // ── Result helpers ────────────────────────────────────────────────────────

  /** Wrap a result string as a MCP text content response. */
  def textContent(mapper: ObjectMapper, text: String): JsonNode = {
    val root    = mapper.createObjectNode()
    val content = mapper.createArrayNode()
    val item    = mapper.createObjectNode()
    item.put("type", "text")
    item.put("text", text)
    content.add(item)
    root.set[ObjectNode]("content", content)
    root
  }

  def jsonContent(mapper: ObjectMapper, data: JsonNode): JsonNode = {
    val root    = mapper.createObjectNode()
    val content = mapper.createArrayNode()
    val item    = mapper.createObjectNode()
    item.put("type", "text")
    item.put("text", mapper.writeValueAsString(data))
    content.add(item)
    root.set[ObjectNode]("content", content)
    root
  }
}

/** Registry of all available MCP tools. */
object ToolRegistry {
  def all(mapper: ObjectMapper): Seq[ToolDef] = {
    import com.newsrx.mcpplugin.tools._
    Seq(
      // Pull Request tools
      new ListPullRequestsTool,
      new GetPullRequestTool,
      new AddPrCommentTool,
      new ClosePullRequestTool,
      new ReopenPullRequestTool,
      new GetPrDiffTool,
      // Issue tools
      new ListIssuesTool,
      new GetIssueTool,
      new CreateIssueTool,
      new UpdateIssueCustomFieldsTool,
      new CloseIssueTool,
      new ReopenIssueTool,
      new AddIssueCommentTool,
      // Milestone tools
      new GetMilestoneTool,
      new ListMilestonesTool,
      new CreateMilestoneTool,
      new UpdateMilestoneTool,
      // Repository tools
      new ListRepositoriesTool,
      new GetRepositoryTool
    )
  }

  /** Build the tools/list result node. */
  def listResult(mapper: ObjectMapper): JsonNode = {
    val root  = mapper.createObjectNode()
    val tools = mapper.createArrayNode()
    all(mapper).foreach { tool =>
      val t = mapper.createObjectNode()
      t.put("name", tool.name)
      t.put("description", tool.description)
      t.set[ObjectNode]("inputSchema", tool.inputSchema(mapper))
      tools.add(t)
    }
    root.set[ObjectNode]("tools", tools)
    root
  }

  def find(name: String, mapper: ObjectMapper): Option[ToolDef] =
    all(mapper).find(_.name == name)
}
