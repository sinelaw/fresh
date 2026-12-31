//! The machine a file is on: what is compared to tell two apart. Never a label
//! or a connection's display string, which two can share.

use serde::{Deserialize, Serialize};

/// The machine a backend's files are on. The same path on two machines names
/// two files.
///
/// A machine is what its connection was asked for. Two ways to ask for one
/// (`far`, `me@far`) are two machines: nothing here knows they are one, and
/// taking two for one would write one's file over the other's.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Machine {
    ThisComputer,
    Ssh {
        user: Option<String>,
        host: String,
        port: Option<u16>,
        /// They can choose the host too (`-J`, `-o HostName=…`).
        extra_args: Vec<String>,
    },
    Kube {
        context: Option<String>,
        namespace: String,
        pod: String,
        container: Option<String>,
    },
    /// Whatever machine the workspace server at this address is on, for this
    /// run ([`Self::is_named_for_good`]).
    WorkspaceServer {
        addr: String,
    },
    /// The remote agent, run on this computer without `ssh`.
    LocalAgent,
}

impl Machine {
    /// Whether the machine has the same name in another run of the editor,
    /// so what is kept for its folders and files is found again under it.
    /// Not a workspace server's: its address changes from run to run, and
    /// another server's can be the same.
    pub fn is_named_for_good(&self) -> bool {
        match self {
            Machine::WorkspaceServer { .. } => false,
            Machine::ThisComputer
            | Machine::Ssh { .. }
            | Machine::Kube { .. }
            | Machine::LocalAgent => true,
        }
    }

    /// What versions before 0.5.14 wrote for another machine in a recovery
    /// entry ([`RecoveryMetadata::host`]): its connection as displayed, which
    /// leaves out SSH's further options. None for one they kept nothing for.
    ///
    /// [`RecoveryMetadata::host`]: crate::recovery_types::RecoveryMetadata::host
    pub fn displayed(&self) -> Option<String> {
        match self {
            Machine::Ssh {
                user, host, port, ..
            } => {
                let user = user.as_ref().map(|u| format!("{u}@")).unwrap_or_default();
                let port = port.map(|p| format!(":{p}")).unwrap_or_default();
                Some(format!("{user}{host}{port}"))
            }
            Machine::Kube {
                context,
                namespace,
                pod,
                container,
            } => {
                let context = context.as_deref().unwrap_or("-");
                let container = container
                    .as_ref()
                    .map(|c| format!("/{c}"))
                    .unwrap_or_default();
                Some(format!("k8s:{context}/{namespace}/{pod}{container}"))
            }
            Machine::ThisComputer | Machine::WorkspaceServer { .. } | Machine::LocalAgent => None,
        }
    }
}
