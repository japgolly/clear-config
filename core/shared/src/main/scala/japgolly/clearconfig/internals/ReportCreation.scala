package japgolly.clearconfig.internals

import cats._
import cats.instances.all._
import cats.syntax.all._
import japgolly.clearconfig.internals.Evaluation._
import japgolly.microlibs.stdlib_ext.StdlibExt._

private[internals] object ReportCreation {

  private def sourceName = SourceName.default

  def apply[F[_]](settings: Report.Settings, r: R[F], s: S[F])(implicit F: Applicative[F]): F[Report] = {
    type M = Map[Key, Map[SourceName, Lookup]]
    def emptyM: M = Map.empty
    implicit def semigroupLookup: Semigroup[Lookup] =
      (a, _) => a // There will never be overlap

    val defaultProps: Option[Map[Key, String]] = {
      val m: Map[Key, String] =
        s.apiData
          .mapOrRemoveValues(_.toList match {
            case Nil                          => None
            case ApiMethod.Get         :: Nil => None
            case ApiMethod.Need        :: Nil => None
            case ApiMethod.GetOrUse(u) :: Nil => Some(u)
            case xs@(_ :: _ :: _) => Some(xs.map {
              case ApiMethod.Get         => "<get>"
              case ApiMethod.Need        => "<need>"
              case ApiMethod.GetOrUse(u) => u
            }.sorted.mkString(" / "))
          })
      if (m.isEmpty) None else Some(m)
    }

    var srcs = r.highToLowPri.map(_._1)

    var fUsed: F[M] =
      s.queryCache
        .toVector
        .traverse { case (k, vof) =>
          vof.highToLowPri.map(svs =>
            k -> svs.foldLeft(Map.empty[SourceName, Lookup]) { (m, sv) =>
              if (m.contains(sv.source)) m else m.updated(sv.source, sv.value)
            }
          )
        }
        .map(_.toMap)

    for (ap <- defaultProps) {
      srcs :+= sourceName
      fUsed = fUsed.map { used =>
        ap.foldLeft(used){ case (q, (k, v)) =>
          q.initAndModifyValue(k, Map.empty, _.updated(sourceName, Lookup.Found(k, v)))
        }
      }
    }

    val usedKeys: Set[Key] =
      s.queryCache.keySet

    val fProbablyUnused: F[M] =
      r.highToLowPri.traverse { case (src, store) =>
        store.allValues.map(
          _.iterator
          .filter(kv => !usedKeys.contains(kv._1))
          .map { case (k, ov) =>
            val lookup: Lookup = ov match {
              case Some(v) => Lookup.Found(k, v)
              case None    => Lookup.ExplicitNone(k)
            }
            k -> Map(src -> lookup)
          }
          .toMap
        )
      }.map(_.foldLeft(emptyM)(_ |+| _))

    val fAllDeps: F[Map[Key, Set[Key]]] =
      r.highToLowPri
        .traverse(_._2.keyDeps)
        .map(_.foldLeft(Map.empty[Key, Set[Key]]) { (acc, deps) =>
          deps.foldLeft(acc) { case (m, (k, vs)) =>
            m.updated(k, m.getOrElse(k, Set.empty) ++ vs)
          }
        })

    val fReport: F[Report] =
      F.map3(fUsed, fProbablyUnused, fAllDeps) { (used0, probablyUnused, allDeps) =>
        val usedActual: Map[Key, Set[SourceName]] =
          used0.foldLeft(Map.empty[Key, Set[SourceName]]) { case (acc, (k, usedValues)) =>
            usedValues.foldLeft(acc) { case (acc2, (src, lookup)) =>
              val actualKey = lookup match {
                case Lookup.Found(k2, _)     => k2
                case Lookup.ExplicitNone(k2) => k2
                case _                       => k
              }
              acc2.initAndModifyValue(actualKey, Set.empty, _ + src)
            }
          }

        val unused0: M =
          usedActual.foldLeft(probablyUnused) { case (m, (k, usedSrcs)) =>
            m.modifyValueOption(k, _.map(_.iterator.filter(kv => !usedSrcs.contains(kv._1)).toMap).filter(_.nonEmpty))
          }

        val (used, unused): (M, M) =
          if (allDeps.isEmpty)
            (used0, unused0)
          else {
            val initialKeys = used0.keySet ++ usedActual.keySet
            var visited     = initialKeys
            var queue       = initialKeys.toList
            while (queue.nonEmpty) {
              val k = queue.head
              queue = queue.tail
              for (dep <- allDeps.getOrElse(k, Set.empty)) {
                if (!visited.contains(dep)) {
                  visited += dep
                  queue = dep :: queue
                }
              }
            }
            val promotedKeys = visited -- initialKeys
            if (promotedKeys.isEmpty)
              (used0, unused0)
            else {
              val toPromote: M = unused0.iterator.filter(kv => promotedKeys.contains(kv._1)).toMap
              (used0 |+| toPromote, unused0 -- toPromote.keySet)
            }
          }

        val keysToObfuscate: Set[Key] =
          s.keysToObfuscate.map(_.toLowerCase)

        Report(srcs, used, unused, settings)
          .obfuscateKeys(k => keysToObfuscate.contains(k.toLowerCase))
      }

    fReport
  }

}
