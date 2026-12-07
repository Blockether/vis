//! The time zone rules that the native gateway gives to `vis-core`.

/// The UTC offset of zone `name` at instant `ms`, in milliseconds.
fn offset_ms(name: &str, ms: i64) -> Option<i64> {
    let zone = jiff::tz::TimeZone::get(name).ok()?;
    let at = jiff::Timestamp::from_millisecond(ms).ok()?;
    i64::from(zone.to_offset(at).seconds()).checked_mul(1000)
}

/// The IANA name of the system zone. A system zone without a name is UTC.
fn system() -> Option<String> {
    jiff::tz::TimeZone::system().iana_name().map(str::to_owned)
}

/// Give `vis-core` the time zone database of this machine.
pub(crate) fn install() {
    vis_core::automation::schedule::install_zone_rules(vis_core::automation::schedule::ZoneRules {
        offset_ms,
        system,
    });
}

#[cfg(test)]
mod tests {
    #[test]
    fn the_gateway_fires_a_warsaw_trigger_at_local_time() {
        super::install();
        let trigger =
            serde_json::json!({"kind":"cron","expression":"30 2 * * *","timezone":"Europe/Warsaw"});
        // 2026-06-01T00:00:00Z -> 02:30 local (+02:00) is 00:30Z.
        let next = vis_core::automation::schedule::next_fire(&trigger, 0, 1_780_272_000_000);
        assert_eq!(next, Ok(Some(1_780_273_800_000)));
    }
}
