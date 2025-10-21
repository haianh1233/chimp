package chimp

import io.circe.Json
import org.slf4j.LoggerFactory
import sttp.model.Header
import sttp.monad.MonadError
import sttp.monad.syntax.*
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

private val logger = LoggerFactory.getLogger(classOf[McpHandler[_]])

/** Creates a Tapir endpoint description, which will handle MCP HTTP server requests, using the provided tools.
  *
  * @param tools
  *   The list of tools to expose.
  * @param path
  *   The path components at which to expose the MCP server.
  *
  * @tparam F
  *   The effect type. Might be `Identity` for a endpoints with synchronous logic.
  */
def mcpEndpoint[F[_]](
    tools: List[ServerTool[?, F]],
    path: List[String],
    name: String = "Chimp MCP server",
    version: String = "1.0.0",
    showJsonSchemaMetadata: Boolean = true
): List[ServerEndpoint[Any, F]] =
  val mcpHandler = new McpHandler(tools, name, version, showJsonSchemaMetadata)

  // POST endpoint for JSON-RPC requests
  val postEndpoint = infallibleEndpoint.post
    .in(path.foldLeft(emptyInput)((inputSoFar, pathComponent) => inputSoFar / pathComponent))
    .in(extractFromRequest(_.headers))
    .in(jsonBody[Json])
    .out(header[Option[String]]("Mcp-Session-Id"))
    .out(statusCode)
    .out(jsonBody[Json])

  val postServerEndpoint: ServerEndpoint[Any, F] = ServerEndpoint.public(
    postEndpoint,
    (me: MonadError[F]) => { (input: (Seq[Header], Json)) =>
      val (headers, json) = input
      given MonadError[F] = me
      mcpHandler
        .handleJsonRpc(json, headers)
        .map { (responseJson, sessionId) =>
          // Check if this is an initialized notification
          val isInitializedNotification = json.hcursor.downField("method").as[String].contains("notifications/initialized")
          val statusCode = if isInitializedNotification then sttp.model.StatusCode.Accepted else sttp.model.StatusCode.Ok
          Right((sessionId, statusCode, responseJson.deepDropNullValues))
        }
    }
  )

  // DELETE endpoint for session termination
  val deleteEndpoint = infallibleEndpoint.delete
    .in(path.foldLeft(emptyInput)((inputSoFar, pathComponent) => inputSoFar / pathComponent))
    .in(header[Option[String]]("Mcp-Session-Id"))
    .out(statusCode)
    .out(jsonBody[Json])

  val deleteServerEndpoint: ServerEndpoint[Any, F] = ServerEndpoint.public(
    deleteEndpoint,
    (me: MonadError[F]) => { (sessionIdOpt: Option[String]) =>
      given MonadError[F] = me
      sessionIdOpt match
        case Some(sessionId) =>
          mcpHandler
            .terminateSession(sessionId)
            .map { success =>
              if success then
                Right((sttp.model.StatusCode.Ok, Json.obj("message" -> Json.fromString("Session terminated successfully"))))
              else
                // Return OK even if session not found - idempotent operation, desired state achieved
                Right((sttp.model.StatusCode.Ok, Json.obj("message" -> Json.fromString("Session already terminated or not found"))))
            }
        case None =>
          Right((sttp.model.StatusCode.BadRequest, Json.obj("error" -> Json.fromString("Missing Mcp-Session-Id header")))).unit
    }
  )

  List(postServerEndpoint, deleteServerEndpoint)
