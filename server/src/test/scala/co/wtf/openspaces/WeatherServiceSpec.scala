package co.wtf.openspaces

import co.wtf.openspaces.weather.{EventLocation, OpenMeteoWeatherService}
import zio.*
import zio.http.*
import zio.test.*

import java.time.LocalDate

object WeatherServiceSpec extends ZIOSpecDefault:

  // The shape Open-Meteo returns for the daily fields we ask for (one null, as it sends for missing values).
  private val sample =
    """{"latitude":38.87,"longitude":-106.98,"timezone":"America/Denver",
      |"daily_units":{"time":"iso8601","weather_code":"wmo code","temperature_2m_max":"°F"},
      |"daily":{"time":["2026-12-06","2026-12-07"],
      |"weather_code":[73,1],
      |"temperature_2m_max":[28.4,35.1],
      |"temperature_2m_min":[9.7,12.2],
      |"precipitation_sum":[0.31,0.0],
      |"snowfall_sum":[4.1,null],
      |"wind_speed_10m_max":[18.2,9.6]}}""".stripMargin

  private val location = Some(EventLocation(38.87, -106.98))

  override def spec = suite("WeatherService")(
    test("parses a daily forecast, describing weather codes and keeping missing values empty") {
      val days = OpenMeteoWeatherService.parse(sample).toOption.get
      assertTrue(
        days.map(_.date) == List("2026-12-06", "2026-12-07"),
        days.map(_.conditions) == List("snow", "mainly clear"),
        days.head.highF.contains(28.4),
        days.head.snowfallInches.contains(4.1),
        days(1).snowfallInches.isEmpty,
      )
    },
    test("reports Open-Meteo's refusal reason") {
      val refused = OpenMeteoWeatherService.parse("""{"error":true,"reason":"Parameter 'end_date' is out of allowed range"}""")
      assertTrue(refused == Left("Weather service refused the request: Parameter 'end_date' is out of allowed range"))
    },
    test("asks for the configured location, the day range and US units") {
      for
        seen    <- Ref.make(Option.empty[URL])
        _       <- TestClient.addRoutes(
                     Routes(Method.GET / "v1" / "forecast" -> handler { (req: Request) =>
                       seen.set(Some(req.url)).as(Response.json(sample))
                     }),
                   )
        client  <- ZIO.service[Client]
        days    <- OpenMeteoWeatherService(client, location).dailyForecast(LocalDate.of(2026, 12, 6), 2)
        url     <- seen.get.someOrFailException
        param    = (name: String) => url.queryParams.getAll(name).headOption
      yield assertTrue(
        days.size == 2,
        param("latitude").contains("38.87"),
        param("longitude").contains("-106.98"),
        param("start_date").contains("2026-12-06"),
        param("end_date").contains("2026-12-07"),
        param("timezone").contains("America/Denver"),
        param("temperature_unit").contains("fahrenheit"),
      )
    }.provide(TestClient.layer),
    test("without a configured location it explains what to set and makes no request") {
      for
        client <- ZIO.service[Client]
        result <- OpenMeteoWeatherService(client, None).dailyForecast(LocalDate.of(2026, 12, 6), 2).either
      yield assertTrue(result.left.exists(_.contains("EVENT_LATITUDE")))
    }.provide(TestClient.layer),
  )
