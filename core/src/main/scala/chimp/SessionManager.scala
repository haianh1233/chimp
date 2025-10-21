package chimp

import java.util.UUID
import java.util.concurrent.ConcurrentHashMap
import java.time.Instant
import scala.jdk.CollectionConverters.*

/** Session information for MCP connections */
case class Session(
    id: String,
    createdAt: Instant,
    lastActivity: Instant
)

/** Manages MCP sessions with automatic cleanup */
class SessionManager:
  private val sessions = ConcurrentHashMap[String, Session]()
  private val sessionTimeoutMinutes = 60 // 1 hour default timeout

  /** Creates a new session and returns the session ID */
  def createSession(): String =
    val sessionId = UUID.randomUUID().toString
    val now = Instant.now()
    val session = Session(sessionId, now, now)
    sessions.put(sessionId, session)
    sessionId

  /** Validates a session ID and updates its last activity time */
  def validateSession(sessionId: String): Boolean =
    Option(sessions.get(sessionId)) match
      case Some(session) =>
        val now = Instant.now()
        val updatedSession = session.copy(lastActivity = now)
        sessions.put(sessionId, updatedSession)
        true
      case None => false

  /** Gets session information if it exists */
  def getSession(sessionId: String): Option[Session] =
    Option(sessions.get(sessionId))

  /** Removes expired sessions (older than sessionTimeoutMinutes) */
  def cleanupExpiredSessions(): Int =
    val now = Instant.now()
    val expiredSessions = sessions.asScala.filter { (_, session) =>
      now.isAfter(session.lastActivity.plusSeconds(sessionTimeoutMinutes * 60))
    }
    expiredSessions.foreach { (sessionId, _) =>
      sessions.remove(sessionId)
    }
    expiredSessions.size

  /** Gets the count of active sessions */
  def getActiveSessionCount: Int = sessions.size()

  /** Removes a specific session */
  def removeSession(sessionId: String): Boolean =
    sessions.remove(sessionId) != null
