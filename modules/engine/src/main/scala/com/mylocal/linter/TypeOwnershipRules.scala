package com.mylocal.linter
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, EnumDeclaration, RecordDeclaration}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present}

import scala.jdk.CollectionConverters.*

object TypeOwnershipRules:
  val scanTopLevelTypeTwoConsumers: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.getTypes.asScala.toSeq.flatMap {
      case enumDeclaration: EnumDeclaration =>
        consumerShortageFinding(context, enumDeclaration.getNameAsString, "enum", lineOf(enumDeclaration))
      case recordDeclaration: RecordDeclaration =>
        consumerShortageFinding(context, recordDeclaration.getNameAsString, "record", lineOf(recordDeclaration))
      case classDeclaration: ClassOrInterfaceDeclaration
          if !classDeclaration.isInterface && isNestableDtoClassCandidate(
            classDeclaration.getNameAsString,
            context.displayPath
          ) =>
        consumerShortageFinding(context, classDeclaration.getNameAsString, "class", lineOf(classDeclaration))
      case _ =>
        Nil
    }

  val topLevelTypeTwoConsumersApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  val scanDuplicateNestedTypeAcrossFiles: RuleScan = (context, _, _) =>
    val index = PlacementRepoIndex.load(context.root)
    index.nestedDeclarationsIn(context.absolutePath).filter(_.meetsNoiseFloor).flatMap { declaration =>
      val duplicates = index.sameShapeNestedSites(
        declaration.simpleName,
        declaration.normalizedDeclaration,
        PlacementRepoIndex.comparisonScopeKey(context.displayPath),
        excludingPath = context.absolutePath
      )
      Maybe
        .when(duplicates.nonEmpty)(
          LintFinding(
            file = context.displayPath,
            line = declaration.line,
            rule = "duplicate-nested-type-across-files",
            message = duplicates
              .sortBy(_.absolutePath.toString)
              .headOption
              .fold("")(duplicate =>
                s"nested type '${declaration.simpleName}' is identical to the nested type at ${context.root.relativize(duplicate.absolutePath)}; extract the shared shape to a top-level type (now with 2+ consumers)"
              )
          )
        )
        .toChunk
    }

  val duplicateNestedTypeAcrossFilesApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  private def isNestableDtoClassCandidate(className: String, displayPath: String): Boolean =
    PlacementRepoIndex.isApiContractPath(displayPath) &&
      !className.endsWith("Request") &&
      !className.endsWith("Response") &&
      !className.endsWith("WebService") &&
      !className.endsWith("Message") &&
      !className.endsWith("Event") &&
      !className.endsWith("Client") &&
      !className.endsWith("Exception") &&
      !className.endsWith("App") &&
      !className.endsWith("Module") &&
      !className.endsWith("Config")

  private def consumerShortageFinding(
      context: JavaLintContext,
      simpleName: String,
      kindKeyword: String,
      line: Int
  ): Seq[LintFinding] =
    val consumers = PlacementRepoIndex.load(context.root).consumerFileCount(simpleName, context.absolutePath)
    Maybe
      .when(consumers < 2)(
        LintFinding(
          file = context.displayPath,
          line = line,
          rule = "top-level-type-two-consumers",
          severity = Severity.Warning,
          message =
            s"top-level $kindKeyword '$simpleName' has $consumers consuming file(s) in the repo; nest it in its owning type, or land it together with the 2+ consumers that justify top-level placement"
        )
      )
      .toChunk
  val preferEntityOwnedEnumApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val scanPreferEntityOwnedEnum: RuleScan = (context, fileIndex, _) =>
    val resolution = annotationNameResolution(fileIndex.compilationUnit)
    val index      = PlacementRepoIndex.typedFieldIndex(context.root)
    fileIndex.compilationUnit.getTypes.asScala.toSeq.flatMap {
      case enumDeclaration: EnumDeclaration =>
        val isPersisted = enumDeclaration.getEntries.asScala.exists { entry =>
          entry.getAnnotations.asScala.exists { annotation =>
            resolution
              .resolve(annotation.getNameAsString)
              .exists(resolved => persistedEnumAnnotations.contains(resolved))
          }
        }
        if isPersisted then
          PlacementRepoIndex.familyKey(context.absolutePath) match
            case Present(family) =>
              val enumSimpleName = enumDeclaration.getNameAsString
              Maybe
                .when(
                  !index.taintedFamilyPackages.contains((family, fileIndex.packageName)) &&
                    index.ownersOf(family, enumSimpleName).isEmpty
                )(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(enumDeclaration),
                    rule = "prefer-entity-owned-enum",
                    severity = Severity.Warning,
                    message =
                      s"persisted enum '$enumSimpleName' has 0 owning entity fields in module family '$family'; nest it in its owning entity or keep a typed entity field referencing it"
                  )
                )
                .toChunk
            case Absent => Nil
        else Nil
        end if
      case _ => Nil
    }

  private val persistedEnumAnnotations = Set(
    "core.framework.db.DBEnumValue",
    "core.framework.mongo.MongoEnumValue"
  )

end TypeOwnershipRules
