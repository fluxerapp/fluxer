#[doc = "How an output stream presents itself to the system mixer."]
#[doc = ""]
#[doc = "On WASAPI the stream joins the audio session `session_guid` instead of the process default"]
#[doc = "session. Once the stream is initialized and before it starts, the session it joined, taken"]
#[doc = "from the stream's own audio client, gets `session_display_name`, `session_icon_path` and"]
#[doc = "the ducking opt-out when `session_ducking_opt_out` is set. On PipeWire `properties` are added"]
#[doc = "to the stream node and a `node.name` among them names the stream. Other hosts ignore it."]
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct OutputStreamIdentity {
    pub session_guid: Option<u128>,
    pub session_display_name: Option<String>,
    pub session_icon_path: Option<String>,
    pub session_ducking_opt_out: bool,
    pub properties: Vec<(String, String)>,
}

impl OutputStreamIdentity {
    #[doc = "The value of the stream property `key`, if one is set."]
    pub fn property(&self, key: &str) -> Option<&str> {
        self.properties
            .iter()
            .find(|(name, _)| name == key)
            .map(|(_, value)| value.as_str())
    }

    #[doc = "Whether the stream's audio session gets a name or an icon."]
    pub fn names_session(&self) -> bool {
        self.session_display_name.is_some() || self.session_icon_path.is_some()
    }
}

#[doc = "The outcome of one change to the audio session an output stream joined. `Failed` holds"]
#[doc = "the HRESULT."]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum OutputSessionStep {
    #[default]
    NotRequested,
    Applied,
    Failed(i32),
}

#[doc = "What an output stream did to its audio session before it started."]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct OutputSessionSetup {
    pub ducking: OutputSessionStep,
    pub naming: OutputSessionStep,
}
