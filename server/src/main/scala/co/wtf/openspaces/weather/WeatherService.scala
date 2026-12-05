package co.wtf.openspaces.weather

import co.wtf.openspaces.discussions.SchedulingService
import zio.*
import zio.http.*
import zio.json.*
import zio.schema.{Schema, derived}

import java.time.LocalDate

/** One day's forecast at the event location, in US units (°F, inches, mph). */
case class DailyForecast(
  date: String,
  conditions: String,
  highF: Option[Double],
  lowF: Option[Double],
  precipitationInches: Option[Double],
  snowfallInches: Option[Double],
  maxWindMph: Option[Double],
) derives Schema

/** Where the event is. Both coordinates come from configuration; with either missing,
  * forecasts are unavailable rather than guessed.
  */
case class EventLocation(latitude: Double, longitude: Double)

object EventLocation:
  def fromEnv: UIO[Option[EventLocation]] =
    for
      lat <- zio.System.env("EVENT_LATITUDE").orElseSucceed(None)
      lon <- zio.System.env("EVENT_LONGITUDE").orElseSucceed(None)
    yield for
      latitude  <- lat.flatMap(_.trim.toDoubleOption)
      longitude <- lon.flatMap(_.trim.toDoubleOption)
    yield EventLocation(latitude, longitude)

trait WeatherService:
  /** Daily forecasts for `days` days from `start` (event time zone). Open-Meteo forecasts
    * about 16 days ahead; a range beyond that fails with its explanation.
    */
  def dailyForecast(start: LocalDate, days: Int): IO[String, List[DailyForecast]]

/** Open-Meteo's forecast API: free, no API key. https://open-meteo.com/en/docs */
class OpenMeteoWeatherService(client: Client, location: Option[EventLocation]) extends WeatherService:
  import OpenMeteoWeatherService.*

  private val forecastUrl =
    URL.decode("https://api.open-meteo.com/v1/forecast").getOrElse(throw new Exception("Bad Open-Meteo URL"))

  def dailyForecast(start: LocalDate, days: Int): IO[String, List[DailyForecast]] =
    location match
      case None =>
        ZIO.fail("The event location is not configured (EVENT_LATITUDE and EVENT_LONGITUDE).")
      case Some(loc) =>
        val end = start.plusDays(days.toLong - 1)
        val request = client.url(
          forecastUrl.addQueryParams(
            QueryParams(
              "latitude"           -> loc.latitude.toString,
              "longitude"          -> loc.longitude.toString,
              "daily"              -> DailyFields.mkString(","),
              "timezone"           -> SchedulingService.conferenceZone.getId,
              "temperature_unit"   -> "fahrenheit",
              "wind_speed_unit"    -> "mph",
              "precipitation_unit" -> "inch",
              "start_date"         -> start.toString,
              "end_date"           -> end.toString,
            ),
          ),
        )
        ZIO
          .scoped(request.get("").flatMap(_.body.asString))
          .mapError(e => s"Weather service unreachable: ${e.getMessage}")
          .flatMap(body => ZIO.fromEither(parse(body)))

object OpenMeteoWeatherService:
  private[weather] val DailyFields =
    List("weather_code", "temperature_2m_max", "temperature_2m_min", "precipitation_sum", "snowfall_sum", "wind_speed_10m_max")

  private case class Daily(
    time: List[String],
    weather_code: List[Option[Int]],
    temperature_2m_max: List[Option[Double]],
    temperature_2m_min: List[Option[Double]],
    precipitation_sum: List[Option[Double]],
    snowfall_sum: List[Option[Double]],
    wind_speed_10m_max: List[Option[Double]],
  ) derives JsonDecoder

  private case class Response(daily: Option[Daily], error: Option[Boolean], reason: Option[String]) derives JsonDecoder

  /** Parse an Open-Meteo response, or its `{"error": true, "reason": ...}` refusal. */
  def parse(body: String): Either[String, List[DailyForecast]] =
    body.fromJson[Response] match
      case Left(err) => Left(s"Unexpected weather response: $err")
      case Right(Response(_, Some(true), reason)) => Left(s"Weather service refused the request: ${reason.getOrElse("no reason given")}")
      case Right(Response(None, _, _)) => Left("Weather response had no daily forecast")
      case Right(Response(Some(d), _, _)) =>
        def at[A](xs: List[Option[A]], i: Int): Option[A] = xs.lift(i).flatten
        Right(
          d.time.indices.toList.map: i =>
            DailyForecast(
              date = d.time(i),
              conditions = at(d.weather_code, i).map(describe).getOrElse("unknown"),
              highF = at(d.temperature_2m_max, i),
              lowF = at(d.temperature_2m_min, i),
              precipitationInches = at(d.precipitation_sum, i),
              snowfallInches = at(d.snowfall_sum, i),
              maxWindMph = at(d.wind_speed_10m_max, i),
            ),
        )

  /** WMO weather interpretation codes, as Open-Meteo documents them. */
  def describe(code: Int): String = code match
    case 0                => "clear sky"
    case 1                => "mainly clear"
    case 2                => "partly cloudy"
    case 3                => "overcast"
    case 45 | 48          => "fog"
    case 51 | 53 | 55     => "drizzle"
    case 56 | 57          => "freezing drizzle"
    case 61 | 63 | 65     => "rain"
    case 66 | 67          => "freezing rain"
    case 71 | 73 | 75     => "snow"
    case 77               => "snow grains"
    case 80 | 81 | 82     => "rain showers"
    case 85 | 86          => "snow showers"
    case 95               => "thunderstorm"
    case 96 | 99          => "thunderstorm with hail"
    case other            => s"weather code $other"

object WeatherService:
  val layer: ZLayer[Client, Nothing, WeatherService] =
    ZLayer.fromZIO:
      for
        client   <- ZIO.service[Client]
        location <- EventLocation.fromEnv
        _        <- ZIO.when(location.isEmpty)(ZIO.logInfo("EVENT_LATITUDE/EVENT_LONGITUDE not set: weather forecasts disabled"))
      yield OpenMeteoWeatherService(client, location)
