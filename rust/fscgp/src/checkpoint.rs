use crate::{Genome, Spec};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use sha2::{Digest, Sha256};
use std::io::{Read, Write};
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "PascalCase")]
pub struct Individual<T> {
    pub genome: Genome<T>,
    pub loss: f64,
    pub complexity: usize,
}
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(rename_all = "PascalCase")]
pub struct Checkpoint<T> {
    pub schema_version: u32,
    pub spec_fingerprint: String,
    pub generation: usize,
    pub random_state: u64,
    pub population: Vec<Individual<T>>,
}
// System.Text.Json rejects non-finite numbers. serde_json otherwise silently
// writes them as null, even when they occur inside a user-defined constant.
fn finite_value(value: &serde_value::Value) -> bool {
    use serde_value::Value;
    match value {
        Value::F32(x) => x.is_finite(),
        Value::F64(x) => x.is_finite(),
        Value::Option(Some(v)) | Value::Newtype(v) => finite_value(v),
        Value::Seq(values) => values.iter().all(finite_value),
        Value::Map(values) => values
            .iter()
            .all(|(k, v)| finite_value(k) && finite_value(v)),
        _ => true,
    }
}
impl<T> Spec<T> {
    pub fn fingerprint(&self) -> String {
        let back = self.back.map(|x| format!("Some({x})")).unwrap_or_default();
        let keys = self
            .ops
            .iter()
            .map(|p| format!("{}:{}", p.key, p.arity))
            .collect::<Vec<_>>()
            .join("|");
        let payload = format!(
            "{}\n{}\n{}\n{}\n{}\n{}",
            self.inputs,
            self.outputs,
            self.nodes,
            back,
            self.constant_count(),
            keys
        );
        format!("{:X}", Sha256::digest(payload.as_bytes()))
    }
    pub fn check_checkpoint(&self, c: &Checkpoint<T>) -> Result<(), String> {
        if c.schema_version != 1
            || c.spec_fingerprint != self.fingerprint()
            || c.population.is_empty()
        {
            return Err("incompatible checkpoint".into());
        }
        for i in &c.population {
            if !i.loss.is_finite() {
                return Err("invalid checkpoint loss".into());
            }
            self.validate(&i.genome)?
        }
        Ok(())
    }
    pub fn load(&self, input: impl Read) -> Result<Checkpoint<T>, String>
    where
        T: DeserializeOwned,
    {
        let c = serde_json::from_reader(input).map_err(|e| e.to_string())?;
        self.check_checkpoint(&c)?;
        Ok(c)
    }
    pub fn save(&self, out: impl Write, c: &Checkpoint<T>) -> Result<(), String>
    where
        T: Serialize,
    {
        self.check_checkpoint(c)?;
        for value in c.population.iter().flat_map(|i| i.genome.constants()) {
            if !finite_value(&serde_value::to_value(value).map_err(|e| e.to_string())?) {
                return Err("non-finite number in checkpoint constants".into());
            }
        }
        serde_json::to_writer_pretty(out, c).map_err(|e| e.to_string())
    }
    pub fn save_genome(&self, out: impl Write, g: &Genome<T>) -> Result<(), String>
    where
        T: Clone + Serialize,
    {
        self.save(
            out,
            &Checkpoint {
                schema_version: 1,
                spec_fingerprint: self.fingerprint(),
                generation: 0,
                random_state: 0,
                population: vec![Individual {
                    genome: g.clone(),
                    loss: 0.0,
                    complexity: 0,
                }],
            },
        )
    }
    pub fn load_genome(&self, input: impl Read) -> Result<Genome<T>, String>
    where
        T: DeserializeOwned,
    {
        let mut c = self.load(input)?;
        if c.population.len() != 1 {
            return Err("expected one genome".into());
        }
        Ok(c.population.pop().unwrap().genome)
    }
}
