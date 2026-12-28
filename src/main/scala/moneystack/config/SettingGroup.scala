package moneystack.config

import zio.Config

import resourceserver.config.SettingReader

/**
  * Settings that are only right together.
  */
private[config] object SettingGroup {

  /**
    * Names each of those that are left out, although others of the group are there.
    *
    * @param settings
    *   the name of each, and whether it is there
    */
  def incomplete(settings: (String, Boolean)*): Config.Error = {
    val (present, absent) = settings.partition(_._2)
    absent
      .map((name, _) =>
        SettingReader
          .refused(name, s"Should be set together with ${present.map(_._1).mkString(" and ")}")
      )
      .reduce(Config.Error.And(_, _))
  }

}
