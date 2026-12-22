use super::*;

pub(super) const MAX_LINKS: usize = 100;

impl Address {
    pub(super) fn require_local(&self, db: &Connection, gateway: &str) -> Result<()> {
        // A verified session starts with its tag and host ID.
        if !self.is_session()
            || !db.query_row(
                "SELECT lower(hex(substr(?1,2,32)))=?2",
                params![self.0, gateway],
                |row| row.get::<_, bool>(0),
            )?
        {
            return Err(denied());
        }
        Ok(())
    }
}

impl Spaces {
    /// The host authenticates the reader and pins ownership of both lists.
    /// Keep unchanged memberships and return generations in the requested order.
    pub fn replace_linked_sessions(
        &mut self,
        admin: &Membership,
        reader: &Membership,
        before: &[(Address, u64)],
        after: &[Address],
        current: impl FnOnce() -> bool,
    ) -> Result<Vec<u64>> {
        if admin.space != reader.space
            || admin.role != Role::Owner
            || reader.role != Role::Member
            || reader.actor.is_session()
            || before.len() > MAX_LINKS
            || after.len() > MAX_LINKS
        {
            return Err(denied());
        }
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let member = |who| lookup(&tx, &self.gateway, &admin.space, who)?.ok_or_else(denied);
        if &member(&admin.actor)? != admin || &member(&reader.actor)? != reader {
            return Err(denied());
        }
        let mut existing = std::collections::BTreeMap::new();
        for (address, generation) in before {
            address.require_local(&tx, &self.gateway)?;
            let row = member(address)?;
            if row.role != Role::Member
                || row.generation.cast_unsigned() != *generation
                || existing.insert(&address.0, *generation).is_some()
            {
                return Err(denied());
            }
        }
        let change = |operation| Self::apply(&tx, &self.gateway, &member(&admin.actor)?, operation);
        for (address, _) in before {
            if !after.contains(address) {
                change(Change::Remove(address))?;
            }
        }
        let mut generations = Vec::with_capacity(after.len());
        for address in after {
            if let Some(generation) = existing.remove(&address.0) {
                generations.push(generation);
            } else {
                // Join rejects duplicate or already linked sessions.
                address.require_local(&tx, &self.gateway)?;
                change(Change::Join(address, Role::Member))?;
                generations.push(member(address)?.generation.cast_unsigned());
            }
        }
        if !current() {
            return Err(denied());
        }
        tx.commit()?;
        Ok(generations)
    }
}
