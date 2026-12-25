package proteus.examples.routeguide.zio

import zio.*
import zio.stream.*

import proteus.client.ZioClientBackend
import proteus.examples.routeguide.*

class RouteGuideClient(backend: ZioClientBackend) {
  def getFeature(point: Point): Task[Feature] =
    backend.client(getFeatureRpc, routeGuideService)(point)

  def listFeatures(rectangle: Rectangle): Task[List[Feature]] =
    backend.client(listFeaturesRpc, routeGuideService)(rectangle).runCollect.map(_.toList)

  def recordRoute(points: List[Point]): Task[RouteSummary] =
    backend.client(recordRouteRpc, routeGuideService)(ZStream.fromIterable(points))

  def routeChat(): Task[List[RouteNote]] = {
    val notes = List(
      RouteNote(Point(0, 1), "First message at (0,1)"),
      RouteNote(Point(0, 2), "Message at (0,2)"),
      RouteNote(Point(0, 1), "Second message at (0,1)"),
      RouteNote(Point(0, 1), "Third message at (0,1)")
    )

    backend.client(routeChatRpc, routeGuideService)(ZStream.fromIterable(notes)).runCollect.map(_.toList)
  }

  val runDemo: Task[Unit] =
    for {
      feature <- getFeature(Point(409146138, -746188906))
      _       <- ZIO.log(if (feature.name.nonEmpty) s"Found feature: ${feature.name}" else "No feature found")

      rectangle = Rectangle(Point(400000000, -750000000), Point(420000000, -730000000))
      features <- listFeatures(rectangle)
      _        <- ZIO.log(s"Listed ${features.length} features")

      points   = List(Point(407838351, -746143763), Point(408122808, -743999179))
      summary <- recordRoute(points)
      _       <- ZIO.log(s"Recorded route: ${summary.pointCount} points, ${summary.distance}m")

      responses <- routeChat()
      _         <- ZIO.log(s"Route chat: received ${responses.length} responses")
    } yield ()

}
