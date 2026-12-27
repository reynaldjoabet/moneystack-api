package moneystack.config

import zio.{Config, ConfigProvider, IO}

import moneystack.config.database.DatabaseConfig
import moneystack.config.dpop.{DpopNonceConfig, ProofStoreConfig}
import moneystack.config.introspection.IntrospectionConfig
import moneystack.config.keys.SigningKeyConfig
import moneystack.config.metrics.MetricsConfig
import moneystack.config.money.MoneyConfig
import moneystack.config.token.AccessTokenConfig
import moneystack.model.{Environment, HostName, Port, PositiveDuration, PublicUrl, RequestLimit}

/**
  * @param requestLimit
  *   how many requests are worked on at the same moment. A starting value and not measured
  * @param drainTime
  *   how long the server still answers after it says that it is not ready
  */
final case class ServerConfig(
    host: HostName,
    port: Port,
    publicUrl: PublicUrl,
    requestLimit: RequestLimit,
    drainTime: PositiveDuration,
    metrics: MetricsConfig,
    accessToken: AccessTokenConfig,
    signingKey: SigningKeyConfig,
    introspection: IntrospectionConfig,
    dpopNonce: DpopNonceConfig,
    proofStore: ProofStoreConfig,
    money: MoneyConfig,
    environment: Environment
)

object ServerConfig {

  /**
    * Everything the server reads from its environment. All mistakes are found at once.
    */
  def load(provider: ConfigProvider): IO[Config.Error, ServerConfig] = provider.load(config)

  private val environment: Config[Environment] =
    SettingReader
      .oneOf("ENVIRONMENT")(
        "production"  -> Environment.Production,
        "development" -> Environment.Development
      )
      .withDefault(Environment.Production)

  private enum ProofStore derives CanEqual {
    case Postgres, Memory
  }

  private def proofStore(environment: Environment): Config[ProofStoreConfig] =
    SettingReader
      .oneOf("PROOF_STORE")("postgres" -> ProofStore.Postgres, "memory" -> ProofStore.Memory)
      .withDefault(ProofStore.Postgres)
      .mapOrFail {
        case ProofStore.Memory if environment == Environment.Production =>
          Left(
            SettingReader
              .refused("PROOF_STORE", "Should be postgres, unless ENVIRONMENT=development")
          )
        case store => Right(store)
      }
      .switch(
        ProofStore.Postgres -> DatabaseConfig.config.map(ProofStoreConfig.Postgres(_)),
        ProofStore.Memory   -> Config.succeed(ProofStoreConfig.Memory)
      )

  private val config: Config[ServerConfig] =
    (SettingReader.text("HOST")(HostName.either).withDefault(HostName("0.0.0.0")) ++
      SettingReader.number("PORT")(Port.either).withDefault(Port(8080)) ++
      SettingReader.text("PUBLIC_URL")(PublicUrl.either) ++
      SettingReader
        .number("MAX_CONCURRENT_REQUESTS")(RequestLimit.either)
        .withDefault(RequestLimit(200)) ++
      ShutdownLimit.drain ++
      MetricsConfig.config ++
      AccessTokenConfig.config ++
      SigningKeyConfig.config ++
      IntrospectionConfig.config ++
      DpopNonceConfig.config ++
      MoneyConfig.config ++
      environment.switch(
        Environment.Production -> proofStore(Environment.Production)
          .map(_ -> Environment.Production),
        Environment.Development -> proofStore(Environment.Development)
          .map(_ -> Environment.Development)
      ))
      .map {
        case (
              host,
              port,
              url,
              limit,
              drain,
              metrics,
              token,
              keys,
              introspection,
              nonce,
              money,
              (store, environment)
            ) =>
          ServerConfig(
            host,
            port,
            url,
            limit,
            drain,
            metrics,
            token,
            keys,
            introspection,
            nonce,
            store,
            money,
            environment
          )
      }
      .mapOrFail(config =>
        // 0 is a free port, and the system never chooses the same one twice
        if (config.port == config.metrics.port && config.port != 0)
          Left(SettingReader.refused(MetricsConfig.PortSetting, "Should not be the same as PORT"))
        else Right(config)
      )

}
