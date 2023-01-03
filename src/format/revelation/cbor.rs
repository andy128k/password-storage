use crate::error::*;
use crate::model::record::*;
use crate::model::tree::{RecordNode, RecordTree};
use crate::utils::typed_list_store::TypedListStore;
use serde::{Deserialize, Serialize};

#[derive(Deserialize, Serialize)]
struct RecordData {
    r#type: Option<String>,
    values: Vec<(String, String)>,
    #[serde(default)]
    children: Vec<RecordData>,
}

pub fn record_tree_from_cbor(data: &[u8]) -> Result<RecordTree> {
    fn read_record(elem: &RecordData) -> Result<RecordNode> {
        let record_type = elem.r#type.as_deref().unwrap_or(RECORD_TYPE_GENERIC.name);
        let record_type: &RecordType = *RECORD_TYPES
            .iter()
            .find(|t| t.name == record_type)
            .ok_or_else(|| format!("Bad record type {:?}.", elem.r#type))?;

        let record = record_from_value(record_type, elem)?;
        if *record_type == RECORD_TYPE_GROUP {
            let children = read_records(&elem.children)?;
            Ok(RecordNode::group(record, &children))
        } else {
            Ok(RecordNode::leaf(record))
        }
    }

    fn read_records(elems: &[RecordData]) -> Result<TypedListStore<RecordNode>> {
        elems.iter().map(|e| read_record(e)).collect()
    }

    let items: Vec<RecordData> = serde_cbor::from_slice(data)?;

    let records = read_records(&items)?;
    Ok(RecordTree { records })
}

fn record_from_value(record_type: &'static RecordType, record_data: &RecordData) -> Result<Record> {
    let mut record = record_type.new_record();
    for field in record_type.fields {
        let field_value: String = record_data
            .values
            .iter()
            .find(|(key, _value)| key == field.name)
            .map_or(String::new(), |(_key, value)| value.clone());
        record.values.insert(field.name.to_owned(), field_value);
    }
    Ok(record)
}

pub fn record_tree_to_cbor(tree: &RecordTree) -> Result<Vec<u8>> {
    fn traverse(tree: &TypedListStore<RecordNode>) -> Result<Vec<RecordData>> {
        tree.iter()
            .map(|node| {
                let mut element = record_to_value(node.record())?;
                if let Some(children) = node.children() {
                    element.children = traverse(children)?;
                }
                Ok(element)
            })
            .collect()
    }

    let items = traverse(&tree.records)?;
    let bytes = serde_cbor::to_vec(&items)?;
    Ok(bytes)
}

fn record_to_value(record: &Record) -> Result<RecordData> {
    let mut data = RecordData {
        r#type: Some(record.record_type.name.to_owned()),
        values: Vec::new(),
        children: Vec::new(),
    };
    for field in record.record_type.fields {
        data.values
            .push((field.name.to_owned(), record.get_field(&field).to_owned()));
    }
    Ok(data)
}
