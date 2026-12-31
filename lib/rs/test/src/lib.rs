// Licensed to the Apache Software Foundation (ASF) under one
// or more contributor license agreements. See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership. The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

pub mod base_one;
pub mod base_two;
pub mod keywords;
pub mod midlayer;
pub mod recursive;
pub mod ultimate;

#[cfg(test)]
mod tests {

    use std::default::Default;

    use super::*;

    #[test]
    fn must_be_able_to_use_constructor() {
        let _ = midlayer::Meal::new(Some(base_one::Noodle::default()), None);
    }

    #[test]
    fn must_be_able_to_use_constructor_with_no_fields() {
        let _ = midlayer::Meal::new(None, None);
    }

    #[test]
    fn must_be_able_to_use_constructor_without_option_wrap() {
        let _ = midlayer::Meal::new(base_one::Noodle::default(), None);
    }

    #[test]
    fn must_be_able_to_use_defaults() {
        let _ = midlayer::Meal {
            noodle: Some(base_one::Noodle::default()),
            ..Default::default()
        };
    }

    fn assert_round_trip<T: thrift::protocol::TSerializable + std::fmt::Debug + PartialEq>(
        original: &T,
    ) {
        use std::io::Cursor;

        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol};

        let mut buf: Vec<u8> = Vec::new();
        original
            .write_to_out_protocol(&mut TBinaryOutputProtocol::new(
                Cursor::new(&mut buf),
                false,
            ))
            .unwrap();
        let read_back =
            T::read_from_in_protocol(&mut TBinaryInputProtocol::new(Cursor::new(buf), false))
                .unwrap();
        assert_eq!(*original, read_back);
    }

    #[test]
    fn must_round_trip_containers_of_unions() {
        use std::collections::{BTreeMap, BTreeSet};

        use thrift::OrderedFloat;

        let spoon = base_one::MeasuringAids::Spoon(base_one::MeasuringSpoon { size: Some(5) });
        let cup = base_one::MeasuringAids::Cup(base_one::MeasuringCup {
            millis: Some(OrderedFloat(250.0)),
        });
        let number = Box::new(base_one::LateUnion::Number(1));
        let text = Box::new(base_one::LateUnion::Text("two".to_owned()));
        assert_round_trip(&base_one::AidContainers {
            aid_list: Some(vec![spoon.clone(), cup.clone()]),
            aid_set: Some(BTreeSet::from([spoon.clone(), cup.clone()])),
            aid_map: Some(BTreeMap::from([(spoon, cup)])),
            late_list: Some(vec![number.clone(), text.clone()]),
            late_set: Some(BTreeSet::from([number.clone(), text.clone()])),
            late_map: Some(BTreeMap::from([(number, text)])),
        });
    }

    #[test]
    fn must_round_trip_types_used_before_their_typedef() {
        use std::collections::{BTreeMap, BTreeSet};

        use thrift::OrderedFloat;

        let a_struct = Box::new(Box::new(base_one::LateStruct {
            number: Some(1),
            next: Some(Box::new(base_one::LateStruct::default())),
        }));
        let an_enum = Box::new(Box::new(base_one::LateEnum::TWO));
        let a_union = Box::new(Box::new(base_one::LaterUnion::Number(2)));
        assert_round_trip(&base_one::LateAliases {
            number: 1,
            number_alias: Some(2),
            data: Some(vec![3]),
            ratio: Some(OrderedFloat(0.5)),
            numbers: Some(vec![4, 5]),
            number_list: Some(vec![6]),
            numbers_by_text: Some(BTreeMap::from([("seven".to_owned(), vec![7])])),
            a_struct: Some(a_struct.clone()),
            struct_list: Some(vec![a_struct.clone()]),
            an_enum: Some(an_enum.clone()),
            enum_set: Some(BTreeSet::from([an_enum.clone()])),
            a_union: Some(a_union.clone()),
            union_list: Some(vec![a_union.clone()]),
            union_map: Some(BTreeMap::from([(a_union.clone(), a_union.clone())])),
        });
        for member in [
            base_one::LateAliasUnion::Number(1),
            base_one::LateAliasUnion::Ratio(OrderedFloat(0.5)),
            base_one::LateAliasUnion::Flag(true),
            base_one::LateAliasUnion::Text("text".to_owned()),
            base_one::LateAliasUnion::Numbers(vec![1, 2]),
            base_one::LateAliasUnion::AStruct(a_struct),
            base_one::LateAliasUnion::AnEnum(an_enum),
            base_one::LateAliasUnion::AUnion(a_union),
        ] {
            assert_round_trip(&member);
        }
    }

    #[test]
    fn must_generate_constants_of_types_used_before_their_typedef() {
        let one = Box::new(base_one::LateEnum::ONE);
        let two = Box::new(base_one::LateEnum::TWO);
        assert_eq!(base_one::ConstLateEnumConst::const_value(), two);
        assert_eq!(
            base_one::ConstLateEnumMapConst::const_value(),
            std::collections::BTreeMap::from([(one, vec![two])])
        );
        assert_eq!(base_one::LATE_TEXT_CONST, "text");
        assert_eq!(base_one::LATE_BINARY_CONST, b"data");
    }

    #[test]
    fn must_round_trip_types_of_indirectly_included_files() {
        assert_round_trip(&ultimate::MealPreparation {
            noodle: Some(base_one::Noodle::new("spelt".to_owned(), 110)),
            aids: Some(vec![base_one::MeasuringAids::Spoon(
                base_one::MeasuringSpoon { size: Some(5) },
            )]),
        });
    }

    #[test]
    fn must_return_exception_used_before_its_typedef() {
        use std::net::{TcpListener, TcpStream};

        use base_one::{LateAliasServiceSyncHandler, TLateAliasServiceSyncClient};
        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol};
        use thrift::server::TProcessor;
        use thrift::transport::{TIoChannel, TTcpChannel};

        struct Handler;

        impl LateAliasServiceSyncHandler for Handler {
            fn handle_numbers(
                &self,
                number: i32,
                _: Box<base_one::LateStructAlias>,
            ) -> thrift::Result<Vec<i32>> {
                Err(base_one::LateAliasError { code: Some(number) }.into())
            }

            fn handle_a_union(
                &self,
                a_union: Box<base_one::LateUnionAlias>,
                _: Vec<Box<base_one::LateEnumAlias>>,
            ) -> thrift::Result<Box<base_one::LateUnionAlias>> {
                Ok(a_union)
            }
        }

        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let address = listener.local_addr().unwrap();
        let server = std::thread::spawn(move || {
            let (stream, _) = listener.accept().unwrap();
            let (read, write) = TTcpChannel::with_stream(stream).split().unwrap();
            base_one::LateAliasServiceSyncProcessor::new(Handler).process(
                &mut TBinaryInputProtocol::new(read, true),
                &mut TBinaryOutputProtocol::new(write, true),
            )
        });
        let (read, write) = TTcpChannel::with_stream(TcpStream::connect(address).unwrap())
            .split()
            .unwrap();
        let mut client = base_one::LateAliasServiceSyncClient::new(
            TBinaryInputProtocol::new(read, true),
            TBinaryOutputProtocol::new(write, true),
        );
        let a_struct = Box::new(Box::new(base_one::LateStruct::default()));
        match client.numbers(7, a_struct) {
            Err(thrift::Error::User(error)) => assert_eq!(
                error.downcast_ref::<base_one::LateAliasError>(),
                Some(&base_one::LateAliasError { code: Some(7) })
            ),
            other => panic!("expected LateAliasError, got {:?}", other),
        }
        server.join().unwrap().unwrap();
    }

    #[test]
    fn must_skip_map_entry_with_unknown_key_and_value() {
        use std::collections::BTreeMap;
        use std::io::Cursor;

        use thrift::protocol::{
            TBinaryInputProtocol, TBinaryOutputProtocol, TFieldIdentifier, TMapIdentifier,
            TOutputProtocol, TSerializable, TStructIdentifier, TType,
        };

        let spoon = base_one::MeasuringAids::Spoon(base_one::MeasuringSpoon { size: Some(5) });
        let mut buf: Vec<u8> = Vec::new();
        let mut prot = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
        prot.write_struct_begin(&TStructIdentifier::new("AidContainers"))
            .unwrap();
        prot.write_field_begin(&TFieldIdentifier::new("aidMap", TType::Map, 3))
            .unwrap();
        prot.write_map_begin(&TMapIdentifier::new(TType::Struct, TType::Struct, 2))
            .unwrap();
        for _ in 0..2 {
            prot.write_struct_begin(&TStructIdentifier::new("MeasuringAids"))
                .unwrap();
            prot.write_field_begin(&TFieldIdentifier::new("unknown", TType::I32, 99))
                .unwrap();
            prot.write_i32(42).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
        }
        spoon.write_to_out_protocol(&mut prot).unwrap();
        spoon.write_to_out_protocol(&mut prot).unwrap();
        prot.write_map_end().unwrap();
        prot.write_field_end().unwrap();
        prot.write_field_stop().unwrap();
        prot.write_struct_end().unwrap();
        drop(prot);

        let read_back = base_one::AidContainers::read_from_in_protocol(
            &mut TBinaryInputProtocol::new(Cursor::new(buf), false),
        )
        .unwrap();
        assert_eq!(
            read_back.aid_map,
            Some(BTreeMap::from([(spoon.clone(), spoon)]))
        );
    }

    #[test]
    fn unknown_union_variant_in_struct_field_is_treated_as_none() {
        use std::io::Cursor;

        use thrift::protocol::{
            TBinaryInputProtocol, TBinaryOutputProtocol, TFieldIdentifier, TOutputProtocol,
            TSerializable, TStructIdentifier, TType,
        };

        // Serialize AidKit with an unknown union variant (id=99), verify it deserializes as None.

        let mut write_buf: Vec<u8> = Vec::new();
        {
            let cursor = Cursor::new(&mut write_buf);
            let mut prot = TBinaryOutputProtocol::new(cursor, false);

            prot.write_struct_begin(&TStructIdentifier {
                name: "AidKit".to_owned(),
            })
            .unwrap();
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Struct,
                id: Some(1),
            })
            .unwrap();
            prot.write_struct_begin(&TStructIdentifier {
                name: "MeasuringAids".to_owned(),
            })
            .unwrap();
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::I32,
                id: Some(99),
            })
            .unwrap();
            prot.write_i32(42).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
        }

        let read_cursor = Cursor::new(write_buf);
        let mut rprot = TBinaryInputProtocol::new(read_cursor, false);
        let kit = base_one::AidKit::read_from_in_protocol(&mut rprot)
            .expect("forward-compat deserialization should succeed");

        assert!(
            kit.aid.is_none(),
            "unknown union variant should result in None field (forward compat)"
        );
    }

    #[test]
    fn union_with_known_and_unknown_fields_deserializes_to_known_variant() {
        use std::io::Cursor;

        use thrift::protocol::{
            TBinaryInputProtocol, TBinaryOutputProtocol, TFieldIdentifier, TOutputProtocol,
            TSerializable, TStructIdentifier, TType,
        };

        // Regression test for total_field_count: a newer server may send a union
        // with a recognised variant (id=2, MeasuringCup) plus an extra unknown
        // field (id=99).  The deserializer must return the known variant rather
        // than failing with "received multiple fields for union".
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut prot = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
            prot.write_struct_begin(&TStructIdentifier {
                name: "MeasuringAids".to_owned(),
            })
            .unwrap();
            // Known variant: MeasuringCup (field id=2)
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Struct,
                id: Some(2),
            })
            .unwrap();
            prot.write_struct_begin(&TStructIdentifier {
                name: "MeasuringCup".to_owned(),
            })
            .unwrap();
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Double,
                id: Some(1),
            })
            .unwrap();
            prot.write_double(250.0).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
            prot.write_field_end().unwrap();
            // Unknown field from a newer schema (field id=99)
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::I32,
                id: Some(99),
            })
            .unwrap();
            prot.write_i32(0).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
        }

        let aids = base_one::MeasuringAids::read_from_in_protocol(&mut TBinaryInputProtocol::new(
            Cursor::new(buf),
            false,
        ))
        .expect("union with a known variant plus an unknown field must deserialize successfully");

        assert!(
            matches!(aids, base_one::MeasuringAids::Cup(_)),
            "known variant (Cup) must be returned when an unknown field is also present"
        );
    }

    #[test]
    fn nested_union_unknown_variant_does_not_corrupt_stream() {
        use std::io::Cursor;

        use thrift::protocol::{
            TBinaryInputProtocol, TBinaryOutputProtocol, TFieldIdentifier, TOutputProtocol,
            TSerializable, TStructIdentifier, TType,
        };

        // Regression test for stream corruption: when suppress_unknown catches
        // an UnknownUnionVariant error from a union field whose variant value is
        // itself a union, the outer union's Stop byte must have been consumed
        // before the error propagates.  If it hasn't, the enclosing struct loop
        // reads that orphaned 0x00 as its own Stop and silently drops every
        // subsequent field.
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut prot = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
            // InstrumentBox
            prot.write_struct_begin(&TStructIdentifier {
                name: "InstrumentBox".to_owned(),
            })
            .unwrap();
            // field 1: InstrumentUnion
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Struct,
                id: Some(1),
            })
            .unwrap();
            // InstrumentUnion: known variant 1 whose value (MeasuringAids) carries
            // only an unknown sub-variant, so MeasuringAids::read returns
            // UnknownUnionVariant, which propagates via ? before InstrumentUnion
            // has consumed its own Stop byte.
            prot.write_struct_begin(&TStructIdentifier {
                name: "InstrumentUnion".to_owned(),
            })
            .unwrap();
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Struct,
                id: Some(1),
            })
            .unwrap();
            prot.write_struct_begin(&TStructIdentifier {
                name: "MeasuringAids".to_owned(),
            })
            .unwrap();
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::I32,
                id: Some(99),
            })
            .unwrap();
            prot.write_i32(0).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap(); // InstrumentUnion's Stop
            prot.write_struct_end().unwrap();
            prot.write_field_end().unwrap();
            // field 2: tag=42 — must survive even if field 1 triggers suppress_unknown
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::I32,
                id: Some(2),
            })
            .unwrap();
            prot.write_i32(42).unwrap();
            prot.write_field_end().unwrap();
            prot.write_field_stop().unwrap();
            prot.write_struct_end().unwrap();
        }

        let ibox = base_one::InstrumentBox::read_from_in_protocol(&mut TBinaryInputProtocol::new(
            Cursor::new(buf),
            false,
        ))
        .expect("struct with a nested unknown union variant must deserialize without error");

        assert!(
            ibox.instrument.is_none(),
            "outer union with nested unknown variant must become None"
        );
        assert_eq!(
            ibox.tag,
            Some(42),
            "field following a suppressed union must not be silently dropped due to stream corruption"
        );
    }

    // ---- Rust keywords as Thrift names (THRIFT-6406) ----
    //
    // thrifts/Keywords.thrift uses names that are Rust keywords. The
    // generated code has to escape them, otherwise it does not compile.
    // Keywords of later editions become raw identifiers, the others get a
    // trailing underscore.

    #[test]
    fn keyword_field_names_are_escaped() {
        use std::io::Cursor;
        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol, TSerializable};

        let original = keywords::KeywordFields {
            r#async: Some(1),
            r#await: Some(2),
            r#dyn: Some(3),
            r#try: Some(4),
            r#gen: Some(5),
            type_: Some(6),
            match_: Some(7),
        };
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut o = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
            original.write_to_out_protocol(&mut o).unwrap();
        }
        let read_back = keywords::KeywordFields::read_from_in_protocol(
            &mut TBinaryInputProtocol::new(Cursor::new(buf), false),
        )
        .unwrap();
        assert_eq!(original, read_back);
    }

    #[test]
    fn keyword_type_names_are_escaped() {
        assert_round_trip(&keywords::KeywordType { number: Some(1) });
        assert_round_trip(&ultimate::Self_ {
            next: Some(Box::new(ultimate::Self_::default())),
        });
        assert_round_trip(&base_two::Seat {
            place: Some(base_two::Self_::TABLE),
        });
    }

    // Only has to compile: the client methods carry the escaped names, and
    // proc, which Rust no longer reserves, keeps its name.
    #[allow(dead_code)]
    fn keyword_method_names_are_escaped(
        client: &mut impl keywords::TKeywordMethodsSyncClient,
    ) -> thrift::Result<()> {
        client.r#gen(1, 2)?;
        client.r#try()?;
        client.type_(3)?;
        client.match_()?;
        client.r#await(4)?;
        client.proc()
    }

    // ---- Recursion depth limiting (THRIFT-6057) ----
    //
    // These exercise the generated read/write recursion guard (a thread-local
    // DepthGuard acquired at the top of every struct/union read_from_in_protocol
    // and write_to_out_protocol) through full round-trips over the recursive
    // types in test/Recursive.thrift, not by poking the guard directly.
    //
    // NB: both skip() and the struct-read guard raise ProtocolErrorKind::DepthLimit,
    // so a crafted over-limit payload must use the *known* recursive field (id 1,
    // a struct) which the generated reader matches-and-recurses into -- an unknown
    // field would be skip()-ed and trip the unrelated skip guard. The over-limit
    // assertions therefore also rely on the master baseline (no DepthGuard emitted)
    // to confirm the new guard -- not skip -- is what fires.

    const LIMIT: usize = 64;

    fn build_co_rec(depth: usize) -> recursive::CoRec {
        if depth <= 1 {
            recursive::CoRec { other: None }
        } else {
            recursive::CoRec {
                other: Some(Box::new(build_co_rec2(depth - 1))),
            }
        }
    }

    fn build_co_rec2(depth: usize) -> recursive::CoRec2 {
        if depth <= 1 {
            recursive::CoRec2 { other: None }
        } else {
            recursive::CoRec2 {
                other: Some(build_co_rec(depth - 1)),
            }
        }
    }

    fn build_co_error(depth: usize) -> recursive::CoError {
        if depth <= 1 {
            recursive::CoError { other: None }
        } else {
            recursive::CoError {
                other: Some(Box::new(build_co_error2(depth - 1))),
            }
        }
    }

    fn build_co_error2(depth: usize) -> recursive::CoError2 {
        if depth <= 1 {
            recursive::CoError2 { other: None }
        } else {
            recursive::CoError2 {
                other: Some(build_co_error(depth - 1)),
            }
        }
    }

    // Write a `depth`-deep nesting of structs that each carry the recursive
    // field (id 1, a struct) using raw protocol calls, so no write-side guard is
    // involved -- reading it back through a generated reader is what must trip
    // the read-side guard.
    fn write_nested_chain(prot: &mut dyn thrift::protocol::TOutputProtocol, depth: usize) {
        use thrift::protocol::{TFieldIdentifier, TOutputProtocol, TStructIdentifier, TType};
        prot.write_struct_begin(&TStructIdentifier {
            name: "Rec".to_owned(),
        })
        .unwrap();
        if depth > 1 {
            prot.write_field_begin(&TFieldIdentifier {
                name: None,
                field_type: TType::Struct,
                id: Some(1),
            })
            .unwrap();
            write_nested_chain(prot, depth - 1);
            prot.write_field_end().unwrap();
        }
        prot.write_field_stop().unwrap();
        prot.write_struct_end().unwrap();
    }

    fn assert_depth_limit<T: std::fmt::Debug>(result: thrift::Result<T>) {
        match result {
            Err(thrift::Error::Protocol(pe)) => assert_eq!(
                pe.kind,
                thrift::ProtocolErrorKind::DepthLimit,
                "expected DepthLimit, got {:?}",
                pe
            ),
            other => panic!("expected DepthLimit protocol error, got {:?}", other),
        }
    }

    #[test]
    fn recursion_depth_struct_round_trip_and_limit() {
        use std::io::Cursor;
        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol, TSerializable};

        // A chain exactly at the limit round-trips and is value-preserving.
        let original = build_co_rec(LIMIT);
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut o = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
            original
                .write_to_out_protocol(&mut o)
                .expect("at-limit write must succeed");
        }
        let read_back = recursive::CoRec::read_from_in_protocol(&mut TBinaryInputProtocol::new(
            Cursor::new(buf),
            false,
        ))
        .expect("at-limit read must succeed");
        assert_eq!(original, read_back);

        // One level past the limit: the write is rejected (counter restored on drop).
        let mut o = TBinaryOutputProtocol::new(Cursor::new(Vec::new()), false);
        assert_depth_limit(build_co_rec(LIMIT + 1).write_to_out_protocol(&mut o));

        // One level past the limit: a crafted payload is rejected on read.
        let mut deep: Vec<u8> = Vec::new();
        {
            // craft with an unbounded writer so the bound is exercised only on read
            let mut o = TBinaryOutputProtocol::with_config(
                Cursor::new(&mut deep),
                false,
                thrift::TConfiguration::no_limits(),
            );
            write_nested_chain(&mut o, LIMIT + 1);
        }
        assert_depth_limit(recursive::CoRec::read_from_in_protocol(
            &mut TBinaryInputProtocol::new(Cursor::new(deep), false),
        ));
    }

    #[test]
    fn recursion_depth_exception_round_trip_and_limit() {
        use std::io::Cursor;
        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol, TSerializable};

        let original = build_co_error(LIMIT);
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut o = TBinaryOutputProtocol::new(Cursor::new(&mut buf), false);
            original
                .write_to_out_protocol(&mut o)
                .expect("at-limit write must succeed");
        }
        let read_back = recursive::CoError::read_from_in_protocol(&mut TBinaryInputProtocol::new(
            Cursor::new(buf),
            false,
        ))
        .expect("at-limit read must succeed");
        assert_eq!(original, read_back);

        let mut o = TBinaryOutputProtocol::new(Cursor::new(Vec::new()), false);
        assert_depth_limit(build_co_error(LIMIT + 1).write_to_out_protocol(&mut o));

        let mut deep: Vec<u8> = Vec::new();
        {
            // craft with an unbounded writer so the bound is exercised only on read
            let mut o = TBinaryOutputProtocol::with_config(
                Cursor::new(&mut deep),
                false,
                thrift::TConfiguration::no_limits(),
            );
            write_nested_chain(&mut o, LIMIT + 1);
        }
        assert_depth_limit(recursive::CoError::read_from_in_protocol(
            &mut TBinaryInputProtocol::new(Cursor::new(deep), false),
        ));
    }

    #[test]
    fn recursion_depth_union_read_limit() {
        use std::io::Cursor;
        use thrift::protocol::{TBinaryInputProtocol, TBinaryOutputProtocol, TSerializable};

        // CoUnion has only the recursive variant (no leaf), so a finite value
        // cannot be constructed/written; exercise the union read guard with a
        // crafted over-limit payload.
        let mut deep: Vec<u8> = Vec::new();
        {
            // craft with an unbounded writer so the bound is exercised only on read
            let mut o = TBinaryOutputProtocol::with_config(
                Cursor::new(&mut deep),
                false,
                thrift::TConfiguration::no_limits(),
            );
            write_nested_chain(&mut o, LIMIT + 1);
        }
        assert_depth_limit(recursive::CoUnion::read_from_in_protocol(
            &mut TBinaryInputProtocol::new(Cursor::new(deep), false),
        ));
    }

    // The bound lives in the protocol's struct read/write, so it applies to every
    // generated type uniformly; the binary tests above cover struct/union/exception
    // routing. This confirms the compact protocol enforces the same bound.
    #[test]
    fn recursion_depth_compact_round_trip_and_limit() {
        use std::io::Cursor;
        use thrift::protocol::{TCompactInputProtocol, TCompactOutputProtocol, TSerializable};

        let original = build_co_rec(LIMIT);
        let mut buf: Vec<u8> = Vec::new();
        {
            let mut o = TCompactOutputProtocol::new(Cursor::new(&mut buf));
            original
                .write_to_out_protocol(&mut o)
                .expect("at-limit write must succeed");
        }
        let read_back = recursive::CoRec::read_from_in_protocol(&mut TCompactInputProtocol::new(
            Cursor::new(buf),
        ))
        .expect("at-limit read must succeed");
        assert_eq!(original, read_back);

        let mut o = TCompactOutputProtocol::new(Cursor::new(Vec::new()));
        assert_depth_limit(build_co_rec(LIMIT + 1).write_to_out_protocol(&mut o));

        let mut deep: Vec<u8> = Vec::new();
        {
            // craft with an unbounded writer so the bound is exercised only on read
            let mut o = TCompactOutputProtocol::with_config(
                Cursor::new(&mut deep),
                thrift::TConfiguration::no_limits(),
            );
            write_nested_chain(&mut o, LIMIT + 1);
        }
        assert_depth_limit(recursive::CoRec::read_from_in_protocol(
            &mut TCompactInputProtocol::new(Cursor::new(deep)),
        ));
    }
}
