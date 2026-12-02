//! Strict node output models for protocol-level lock queries and creation events.

use concordium_base::{
    common::{
        CborDeserialize, CborSerialize,
        cbor::{
            CborDecoder, CborDeserialize, CborEncoder, CborMapEncoder, CborSerializationError,
            CborSerializationResult, CborSerialize,
        },
        types::TransactionTime,
    },
    protocol_level_locks::{LockAccountFunds, LockCapability, LockId, LockRecipients, LockVariant},
    protocol_level_tokens::{CborHolderAccount, RawCbor, TokenId},
};

/// CBOR-encoded result of the `GetLockInfo` query.
#[derive(Debug, Clone, Eq, PartialEq, CborSerialize, CborDeserialize)]
pub struct LockInfo {
    /// The lock identifier.
    pub lock: LockId,
    /// Configuration of the lock.
    pub config: LockConfig,
    /// The locked balances currently controlled by the lock.
    pub funds: Vec<LockAccountFunds>,
}

/// Effective capabilities for an account, including implicit holder funding.
#[derive(Debug, Clone, Eq, PartialEq, CborSerialize, CborDeserialize)]
pub struct LockRole {
    /// Account receiving the capabilities.
    pub account: CborHolderAccount,
    /// Effective capabilities; output decoding permits an empty list.
    pub roles: Vec<LockCapability>,
}

/// Flat CBOR output configuration; decoding rejects unknown versions, variants, and capabilities.
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum LockConfig {
    /// Version zero with a required `simpleV0` variant on the wire.
    V0(LockConfigV0),
}

/// Version-zero output configuration with effective operation permissions.
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct LockConfigV0 {
    /// Variant specified at creation.
    pub variant: LockVariant,
    /// Accounts permitted to receive locked funds.
    pub recipients: LockRecipients,
    /// Accounts permitted to hold locked funds.
    pub holders: Vec<CborHolderAccount>,
    /// Expiry time of the lock.
    pub expiry: TransactionTime,
    /// Effective operation permissions, independent of recipient membership.
    pub roles: Vec<LockRole>,
    /// Token identifiers permitted in the lock.
    pub tokens: Vec<TokenId>,
    /// Opaque metadata bytes, not checked for nested CBOR validity.
    pub metadata: Option<RawCbor>,
}

impl CborSerialize for LockConfig {
    fn serialize<C: CborEncoder>(&self, encoder: C) -> Result<(), C::WriteError> {
        let Self::V0(config) = self;
        let mut map = encoder.encode_map()?;
        map.serialize_entry("version", &0u64)?;
        map.serialize_entry("variant", &config.variant)?;
        map.serialize_entry("recipients", &config.recipients)?;
        map.serialize_entry("holders", &config.holders)?;
        map.serialize_entry("expiry", &config.expiry)?;
        map.serialize_entry("roles", &config.roles)?;
        map.serialize_entry("tokens", &config.tokens)?;
        if let Some(metadata) = &config.metadata {
            map.serialize_entry("metadata", metadata)?;
        }
        map.end()
    }
}

impl CborDeserialize for LockConfig {
    fn deserialize<C: CborDecoder>(decoder: C) -> CborSerializationResult<Self> {
        // Keep the wire map flat and pass decoder options through to all nested fields.
        #[derive(CborDeserialize)]
        struct WireConfig {
            version: u64,
            variant: LockVariant,
            recipients: LockRecipients,
            holders: Vec<CborHolderAccount>,
            expiry: TransactionTime,
            roles: Vec<LockRole>,
            tokens: Vec<TokenId>,
            metadata: Option<RawCbor>,
        }

        let wire = WireConfig::deserialize(decoder)?;
        match wire.version {
            0 => Ok(Self::V0(LockConfigV0 {
                variant: wire.variant,
                recipients: wire.recipients,
                holders: wire.holders,
                expiry: wire.expiry,
                roles: wire.roles,
                tokens: wire.tokens,
                metadata: wire.metadata,
            })),
            version => Err(CborSerializationError::invalid_data(format_args!(
                "unsupported lock configuration version {version}"
            ))),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use concordium_base::{
        common::cbor::{self, value::Value},
        contracts_common::AccountAddress,
        protocol_level_locks::{LockMetadata, LockedTokenAmount},
        protocol_level_tokens::TokenAmount,
    };
    use std::collections::HashMap;

    const ADDRESS: AccountAddress = AccountAddress([
        0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x0E, 0x0F,
        0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18, 0x19, 0x1A, 0x1B, 0x1C, 0x1D, 0x1E,
        0x1F, 0x20,
    ]);

    fn output() -> LockConfig {
        LockConfig::V0(LockConfigV0 {
            variant: LockVariant::SimpleV0,
            recipients: LockRecipients::Any,
            holders: vec![ADDRESS.into()],
            expiry: TransactionTime::from_seconds(1804806000),
            roles: vec![LockRole {
                account: ADDRESS.into(),
                roles: vec![LockCapability::Fund, LockCapability::Send],
            }],
            tokens: vec!["tT".parse().unwrap()],
            metadata: None,
        })
    }

    #[test]
    fn output_matches_fixed_fixture() {
        let output_fixture = "a765726f6c657381a265726f6c6573826466756e646473656e64676163636f756e74d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f2066657870697279c11a6b93277066746f6b656e738162745467686f6c6465727381d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f206776617269616e746873696d706c6556306776657273696f6e006a726563697069656e747363616e79";
        assert_eq!(hex::encode(cbor::cbor_encode(&output())), output_fixture);
        assert_eq!(
            cbor::cbor_decode::<LockConfig>(hex::decode(output_fixture).unwrap()).unwrap(),
            output()
        );
    }

    #[test]
    fn recipient_modes_round_trip() {
        for recipients in [
            LockRecipients::Any,
            LockRecipients::Limited(vec![]),
            LockRecipients::Limited(vec![ADDRESS.into(), ADDRESS.into()]),
        ] {
            let mut output = output();
            let LockConfig::V0(config) = &mut output;
            config.recipients = recipients;
            assert_eq!(
                cbor::cbor_decode::<LockConfig>(cbor::cbor_encode(&output)).unwrap(),
                output
            );
        }
    }

    #[test]
    fn opaque_metadata_bytes_round_trip() {
        for bytes in [
            vec![0xff],
            vec![1],
            hex::decode("a1646e616d6501").unwrap(),
            cbor::cbor_encode(&LockMetadata {
                name: Some("Vesting lock".into()),
                description: Some("Tokens locked by vesting schedule".into()),
                additional: HashMap::from([
                    ("issuer".into(), Value::Text("Concordium".into())),
                    ("version".into(), Value::Positive(1)),
                ]),
            }),
        ] {
            let mut output = output();
            let LockConfig::V0(config) = &mut output;
            config.metadata = Some(RawCbor::from(bytes));
            let options =
                cbor::SerializationOptions::default().unknown_map_keys(cbor::UnknownMapKeys::Fail);
            assert_eq!(
                cbor::cbor_decode_with_options::<LockConfig>(cbor::cbor_encode(&output), options)
                    .unwrap(),
                output
            );
        }
    }

    fn info(recipients: LockRecipients, metadata: Option<RawCbor>) -> LockInfo {
        LockInfo {
            lock: LockId {
                account_index: 10001,
                sequence_number: 5,
                creation_order: 0,
            },
            config: LockConfig::V0(LockConfigV0 {
                variant: LockVariant::SimpleV0,
                recipients,
                holders: vec![CborHolderAccount::from(ADDRESS)],
                expiry: TransactionTime::from_seconds(1804806000),
                roles: vec![LockRole {
                    account: CborHolderAccount::from(ADDRESS),
                    roles: vec![LockCapability::Fund, LockCapability::Send],
                }],
                tokens: vec!["tT".parse().unwrap()],
                metadata,
            }),
            funds: vec![LockAccountFunds {
                account: CborHolderAccount::from(ADDRESS),
                amounts: vec![LockedTokenAmount {
                    token: "tT".parse().unwrap(),
                    amount: TokenAmount::from_raw(12300, 3),
                }],
            }],
        }
    }

    #[test]
    fn lock_info_fixture_limited_metadata_round_trips() {
        let value = info(
            LockRecipients::Limited(vec![CborHolderAccount::from(ADDRESS)]),
            Some(metadata()),
        );
        let expected = "a3646c6f636bd99fd88319271105006566756e647381a2676163636f756e74d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f2067616d6f756e747381a265746f6b656e62745466616d6f756e74c4822219300c66636f6e666967a865726f6c657381a265726f6c6573826466756e646473656e64676163636f756e74d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f2066657870697279c11a6b93277066746f6b656e738162745467686f6c6465727381d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f206776617269616e746873696d706c6556306776657273696f6e00686d657461646174615848a4646e616d656c56657374696e67206c6f636b666973737565726a436f6e636f726469756d6776657273696f6e016b6465736372697074696f6e6d546f6b656e73206c6f636b65646a726563697069656e747381d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f20";
        assert_eq!(hex::encode(cbor::cbor_encode(&value)), expected);
        assert_eq!(
            cbor::cbor_decode::<LockInfo>(&hex::decode(expected).unwrap()).unwrap(),
            value
        );
    }

    #[test]
    fn lock_info_fixture_any_recipients_round_trips() {
        let value = info(LockRecipients::Any, Some(metadata()));
        let encoded = cbor::cbor_encode(&value);
        let expected = "a3646c6f636bd99fd88319271105006566756e647381a2676163636f756e74d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f2067616d6f756e747381a265746f6b656e62745466616d6f756e74c4822219300c66636f6e666967a865726f6c657381a265726f6c6573826466756e646473656e64676163636f756e74d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f2066657870697279c11a6b93277066746f6b656e738162745467686f6c6465727381d99d73a201d99d71a1011903970358200102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f206776617269616e746873696d706c6556306776657273696f6e00686d657461646174615848a4646e616d656c56657374696e67206c6f636b666973737565726a436f6e636f726469756d6776657273696f6e016b6465736372697074696f6e6d546f6b656e73206c6f636b65646a726563697069656e747363616e79";
        assert_eq!(hex::encode(encoded), expected);
        assert_eq!(
            cbor::cbor_decode::<LockInfo>(&hex::decode(expected).unwrap()).unwrap(),
            value
        );
    }

    fn metadata() -> RawCbor {
        LockMetadata {
            name: Some("Vesting lock".into()),
            description: Some("Tokens locked".into()),
            additional: HashMap::from([
                ("issuer".into(), Value::Text("Concordium".into())),
                ("version".into(), Value::Positive(1)),
            ]),
        }
        .encode_raw_cbor()
    }

    #[test]
    fn lock_info_round_trips_config_variants() {
        let variants = [
            info(
                LockRecipients::Limited(vec![CborHolderAccount::from(ADDRESS)]),
                None,
            ),
            info(
                LockRecipients::Limited(vec![CborHolderAccount::from(ADDRESS)]),
                Some(metadata()),
            ),
            info(LockRecipients::Any, None),
            info(LockRecipients::Limited(vec![]), None),
        ];
        for value in variants {
            assert_eq!(
                cbor::cbor_decode::<LockInfo>(&cbor::cbor_encode(&value)).unwrap(),
                value
            );
        }
    }
}
