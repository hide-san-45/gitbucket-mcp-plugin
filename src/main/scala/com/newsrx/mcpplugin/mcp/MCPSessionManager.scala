package com.newsrx.mcpplugin.mcp

import java.security.SecureRandom
import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters._

object MCPSessionManager {
  val SessionTimeoutMillis: Long = 30 * 60 * 1000L
  val MaxSessions: Int = 1000

  case class SessionState(
    protocolVersion: String,
    var initialized: Boolean,
    owner: String,
    var lastAccessMillis: Long
  )

  private val sessions = new ConcurrentHashMap[String, SessionState]()
  private val random = new SecureRandom()

  def generateSessionId(): String = {
    val bytes = new Array[Byte](32)
    random.nextBytes(bytes)
    bytes.map(b => f"${b & 0xff}%02x").mkString
  }

  def create(owner: String, protocolVersion: String, nowMillis: Long = System.currentTimeMillis()): String = {
    cleanupExpired(nowMillis)
    enforceLimit()

    var id = generateSessionId()
    while (sessions.putIfAbsent(id, SessionState(protocolVersion, false, owner, nowMillis)) != null) {
      id = generateSessionId()
    }
    id
  }

  def get(sessionId: String, owner: String, nowMillis: Long = System.currentTimeMillis()): Option[SessionState] = {
    Option(sessions.get(sessionId)).flatMap { state =>
      if (nowMillis - state.lastAccessMillis >= SessionTimeoutMillis) {
        sessions.remove(sessionId)
        None
      } else if (state.owner == owner) {
        state.lastAccessMillis = nowMillis
        Some(state)
      } else {
        None
      }
    }
  }

  def terminate(sessionId: String, owner: String): Boolean = {
    Option(sessions.get(sessionId)).filter(_.owner == owner).exists { _ =>
      sessions.remove(sessionId) != null
    }
  }

  def remove(sessionId: String): Option[SessionState] =
    Option(sessions.remove(sessionId))

  def size: Int = sessions.size()

  def clear(): Unit = sessions.clear()

  def cleanupExpired(nowMillis: Long = System.currentTimeMillis()): Int = {
    val expired = sessions.entrySet().asScala.collect {
      case entry if nowMillis - entry.getValue.lastAccessMillis >= SessionTimeoutMillis => entry.getKey
    }.toSeq
    expired.foreach(sessions.remove)
    expired.size
  }

  private def enforceLimit(): Unit = {
    if (sessions.size() >= MaxSessions) {
      val oldest = sessions.entrySet().asScala.minByOption(_.getValue.lastAccessMillis)
      oldest.foreach(entry => sessions.remove(entry.getKey))
    }
  }
}
