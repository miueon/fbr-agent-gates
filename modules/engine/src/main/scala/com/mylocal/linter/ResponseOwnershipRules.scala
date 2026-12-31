package com.mylocal.linter

import com.github.javaparser.StaticJavaParser
import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.AnnotationExpr
import com.mylocal.tooling.LintFinding
import fbrgates.rules.{EngineId, KeyComponent, SemanticIdentity}
import kyo.{Absent, Maybe, Present}

import java.nio.file.Path
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object EndpointRoutes:

  def normalize(classPath: String, methodPath: String): String =
    val segments = (classPath + "/" + methodPath).split("/").toSeq.map(_.trim).filter(_.nonEmpty)
    if segments.isEmpty then "/" else segments.mkString("/", "/", "")
end EndpointRoutes

object ResponseOwnershipRules:

  val sharedResponseRuleId = "webservice-shared-response-declaration"

  private val httpMethodAnnotations = Set("GET", "POST", "PUT", "DELETE", "PATCH")

  private final case class ResponseKey(qualifiedName: String, module: String)

  private final case class EndpointKey(module: String, interfaceName: String, httpMethod: String, route: String)

  private final case class EndpointUse(endpoint: EndpointKey, response: ResponseKey, file: Path, line: Int)

  private final case class DeclInfo(simpleName: String, qualifiedName: String, packageName: String, module: String)

  private final case class FileImports(single: Map[String, String], wildcards: Set[String])

  private final case class ProjectIndex(
      bySimpleName: Map[String, Vector[DeclInfo]],
      byQualified: Map[String, Vector[DeclInfo]],
      endpoints: Vector[EndpointUse]
  )

  private val indexCache = mutable.Map.empty[Path, ProjectIndex]

  val sharedResponseApplicable: JavaLintContext => Boolean = context => isScopedContractPath(context.displayPath)

  val scanSharedResponseDeclaration: RuleScan = (context, _, _) =>
    val index           = projectIndex(context.root)
    val usesByResponse  = index.endpoints.groupBy(_.response)
    val sharedResponses = usesByResponse.filter { case (_, uses) => uses.map(_.endpoint).distinct.size >= 2 }.keySet
    val ownFile         = context.absolutePath.toAbsolutePath.normalize()
    index.endpoints
      .filter(endpointUse => endpointUse.file == ownFile && sharedResponses.contains(endpointUse.response))
      .groupBy(endpointUse => (endpointUse.endpoint, endpointUse.response))
      .values
      .map(_.minBy(_.line))
      .toSeq
      .sortBy(_.line)
      .map { endpointUse =>
        val endpoint = endpointUse.endpoint
        val response = endpointUse.response
        LintFinding(
          file = context.displayPath,
          line = endpointUse.line,
          rule = sharedResponseRuleId,
          message =
            s"shared response declaration '${response.qualifiedName}' is returned by multiple endpoints; ${endpoint.httpMethod} ${endpoint.route} (${endpoint.interfaceName}) must own its response type",
          identity = Present(
            SemanticIdentity(
              EngineId.JavaLint,
              sharedResponseRuleId,
              endpoint.module,
              List(
                KeyComponent("http", endpoint.httpMethod),
                KeyComponent("interface", endpoint.interfaceName),
                KeyComponent("response", response.qualifiedName),
                KeyComponent("responseModule", response.module),
                KeyComponent("route", endpoint.route)
              )
            )
          )
        )
      }

  private def isScopedContractPath(path: String): Boolean =
    val normalized = path.replace('\\', '/')
    normalized.contains("-interface/") || normalized.contains("tools/fixtures/java-lint/sharedresponse/")

  private def moduleOf(relativePath: String): String =
    val marker = "/src/main/java/"
    val index  = relativePath.indexOf(marker)
    if index > 0 then relativePath.substring(0, index)
    else relativePath.split("/").headOption.filter(_.nonEmpty).getOrElse("adhoc")

  private def projectIndex(root: Path): ProjectIndex =
    val key = root.toAbsolutePath.normalize()
    indexCache.synchronized(indexCache.getOrElseUpdate(key, buildIndex(key)))

  private def buildIndex(root: Path): ProjectIndex =
    val declarations = mutable.ArrayBuffer.empty[DeclInfo]
    val candidates   = mutable.ArrayBuffer.empty[EndpointCandidate]
    PlacementRepoIndex.walkJavaFiles(root).foreach { file =>
      parseUnit(file).foreach { unit =>
        val relative = root.relativize(file).toString.replace('\\', '/')
        val module   = moduleOf(relative)
        val pkg      = unit.getPackageDeclaration.toMaybe.map(_.getNameAsString).getOrElse("")
        val imports  = fileImports(unit)
        topLevelTypes(unit).foreach { typeDecl =>
          val qualified = if pkg.isEmpty then typeDecl.getNameAsString else s"$pkg.${typeDecl.getNameAsString}"
          declarations += DeclInfo(typeDecl.getNameAsString, qualified, pkg, module)
        }
        if isScopedContractPath(relative) then candidates ++= extractCandidates(file, module, pkg, imports, unit)
      }
    }
    val decls       = declarations.toVector
    val bySimple    = decls.groupBy(_.simpleName)
    val byQualified = decls.groupBy(_.qualifiedName)
    val endpoints = candidates.toVector.flatMap { candidate =>
      resolveResponse(candidate, bySimple, byQualified).map(response =>
        EndpointUse(candidate.endpoint, response, candidate.file, candidate.line)
      )
    }
    ProjectIndex(bySimpleName = bySimple, byQualified = byQualified, endpoints = endpoints)
  end buildIndex

  private def parseUnit(file: Path): Maybe[CompilationUnit] =
    kyo.Result.catching[Throwable](StaticJavaParser.parse(file.toFile)).toMaybe

  private def fileImports(unit: CompilationUnit): FileImports =
    val singles = mutable.Map.empty[String, String]
    val wild    = mutable.Set.empty[String]
    unit.getImports.asScala.foreach { imp =>
      val name = imp.getNameAsString
      if imp.isAsterisk then wild += name
      else singles.update(name.split('.').last, name)
    }
    FileImports(singles.toMap, wild.toSet)

  private def topLevelTypes(unit: CompilationUnit) =
    unit.getTypes.asScala.toSeq

  private def pathAnnotationValue(annotations: Seq[AnnotationExpr]): Maybe[String] =
    val paths = annotations.filter(_.getNameAsString == "Path")
    paths match
      case Seq(single) => annotationStringValue(single)
      case Seq()       => Present("")
      case _           => Absent

  private final case class EndpointCandidate(
      endpoint: EndpointKey,
      rawReturnType: String,
      file: Path,
      line: Int,
      fromPackage: String,
      imports: FileImports
  )

  private def extractCandidates(
      file: Path,
      module: String,
      pkg: String,
      imports: FileImports,
      unit: CompilationUnit
  ): Vector[EndpointCandidate] =
    val result = Vector.newBuilder[EndpointCandidate]
    topLevelTypes(unit).foreach {
      case iface: ClassOrInterfaceDeclaration if iface.isInterface && iface.getNameAsString.endsWith("WebService") =>
        val qualifiedInterface = if pkg.isEmpty then iface.getNameAsString else s"$pkg.${iface.getNameAsString}"
        pathAnnotationValue(iface.getAnnotations.asScala.toSeq).foreach { interfacePath =>
          iface.getMethods.asScala.foreach { method =>
            if isApiMethod(method) then
              httpMethodOf(method).foreach { httpMethod =>
                pathAnnotationValue(method.getAnnotations.asScala.toSeq).foreach { methodPath =>
                  val route = EndpointRoutes.normalize(interfacePath, methodPath)
                  result += EndpointCandidate(
                    endpoint = EndpointKey(module, qualifiedInterface, httpMethod, route),
                    rawReturnType = method.getType.asString,
                    file = file,
                    line = lineOf(method),
                    fromPackage = pkg,
                    imports = imports
                  )
                }
              }
          }
        }
      case _ => ()
    }
    result.result()
  end extractCandidates

  private def isApiMethod(method: MethodDeclaration): Boolean =
    !method.isPrivate && !method.isStatic && method.getBody.isEmpty

  private def httpMethodOf(method: MethodDeclaration): Maybe[String] =
    val verbs = method.getAnnotations.asScala.toSeq.map(_.getNameAsString).filter(httpMethodAnnotations.contains)
    verbs match
      case Seq(single) => Present(single)
      case _           => Absent

  private def resolveResponse(
      candidate: EndpointCandidate,
      bySimpleName: Map[String, Vector[DeclInfo]],
      byQualified: Map[String, Vector[DeclInfo]]
  ): Maybe[ResponseKey] =
    val raw = candidate.rawReturnType.takeWhile(c => c != 60.toChar).trim
    if raw.isEmpty || raw.contains('[') then Absent
    else
      val pool =
        if raw.contains('.') then
          if raw.headOption.exists(_.isLower) then byQualified.getOrElse(raw, Vector.empty)
          else Vector.empty
        else
          bySimpleName.getOrElse(raw, Vector.empty).filter { decl =>
            decl.packageName == candidate.fromPackage ||
            candidate.imports.single.get(raw).contains(decl.qualifiedName) ||
            candidate.imports.wildcards.contains(decl.packageName)
          }
      val sameModule = pool.filter(_.module == candidate.endpoint.module)
      val preferred  = if sameModule.nonEmpty then sameModule else pool
      preferred.map(decl => ResponseKey(decl.qualifiedName, decl.module)).distinct match
        case Vector(single) => Present(single)
        case _              => Absent
  end resolveResponse
end ResponseOwnershipRules
