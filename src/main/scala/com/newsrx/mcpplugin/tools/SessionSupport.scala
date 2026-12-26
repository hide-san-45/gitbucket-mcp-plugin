package com.newsrx.mcpplugin.tools

import com.newsrx.mcpplugin.mcp.ToolAuthorizationException
import gitbucket.core.model.Account
import gitbucket.core.service.RepositoryService
import gitbucket.core.servlet.Database
import javax.servlet.http.HttpServletRequest

trait SessionSupport {
  protected def blockingSession(implicit request: HttpServletRequest) =
    Database.getSession(request)
}

private[tools] trait RepositoryAuthorization {
  this: RepositoryService =>

  private type DbSession = gitbucket.core.model.Profile.profile.blockingApi.Session

  def requireRepositoryRead(owner: String, repo: String, account: Account)(
    implicit session: DbSession
  ): Unit = {
    if (account == null) {
      throw new ToolAuthorizationException("authentication required")
    }
    getRepository(owner, repo) match {
      case None =>
        throw new ToolAuthorizationException(s"repository $owner/$repo not found")
      case Some(info) if !isReadable(info.repository, Some(account)) =>
        throw new ToolAuthorizationException(s"read access denied for $owner/$repo")
      case Some(_) =>
    }
  }

  def requireRepositoryWrite(owner: String, repo: String, account: Account)(
    implicit session: DbSession
  ): Unit = {
    if (account == null) {
      throw new ToolAuthorizationException("authentication required")
    }
    getRepository(owner, repo) match {
      case None =>
        throw new ToolAuthorizationException(s"repository $owner/$repo not found")
      case Some(info) if !isWritable(info.repository, Some(account)) =>
        throw new ToolAuthorizationException(s"write access denied for $owner/$repo")
      case Some(_) =>
    }
  }
}
