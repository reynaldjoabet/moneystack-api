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
    val (present, absent) = settings.partition((_, isPresent) => isPresent)
    absent
      .map((name, _) =>
        SettingReader
          .invalidSetting(
            name,
            s"Should be set together with ${present.map((settingName, _) => settingName).mkString(" and ")}"
          )
      )
      .reduce(Config.Error.And(_, _))
  }

}
