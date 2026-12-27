//! The machine a backend's files are on: what is compared to tell two
//! apart. Never a label or a connection's display string, which two can
//! share.

use super::{AuthorityPayload, FilesystemSpec, RemoteTransportSpec, SessionAuthoritySpec};
use crate::services::remote::{ConnectionParams, KubeTarget};

/// The machine a backend's files are on. The same path on two machines names
/// two files.
///
/// A machine is what its connection was asked for. Two ways to ask for one
/// (`far`, `me@far`) are two machines: nothing here knows they are one, and
/// taking two for one would write one's file over the other's.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize)]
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
}

impl From<&ConnectionParams> for Machine {
    fn from(params: &ConnectionParams) -> Self {
        Machine::Ssh {
            user: params.user.clone(),
            host: params.host.clone(),
            port: params.port,
            extra_args: params.extra_args.clone(),
        }
    }
}

impl From<&KubeTarget> for Machine {
    fn from(target: &KubeTarget) -> Self {
        Machine::Kube {
            context: target.context.clone(),
            namespace: target.namespace.clone(),
            pod: target.pod.clone(),
            container: target.container.clone(),
        }
    }
}

impl AuthorityPayload {
    /// The machine the files a plugin's backend works on are on.
    pub fn machine(&self) -> Machine {
        match self.filesystem {
            FilesystemSpec::Local => Machine::ThisComputer,
        }
    }
}

impl SessionAuthoritySpec {
    /// The machine of the backend built from this: the
    /// [`Authority::machine`](super::Authority::machine) it gets.
    pub fn machine(&self) -> Machine {
        match self {
            Self::Local => Machine::ThisComputer,
            Self::Plugin(payload) => payload.machine(),
            Self::RemoteAgent(agent) => match &agent.transport {
                RemoteTransportSpec::Ssh {
                    user,
                    host,
                    port,
                    identity_file: _,
                    remote_path: _,
                    extra_args,
                } => Machine::Ssh {
                    user: user.clone(),
                    host: host.clone(),
                    port: *port,
                    extra_args: extra_args.clone(),
                },
                RemoteTransportSpec::KubectlExec {
                    context,
                    namespace,
                    pod,
                    container,
                    workspace: _,
                } => Machine::Kube {
                    context: context.clone(),
                    namespace: namespace.clone(),
                    pod: pod.clone(),
                    container: container.clone(),
                },
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A backend's machine is the one its kept spec has.
    #[test]
    fn a_backend_and_its_spec_name_one_machine() {
        let params = ConnectionParams {
            user: Some("me".into()),
            host: "far".into(),
            port: Some(2222),
            identity_file: Some("/key".into()),
            extra_args: vec!["-J".into(), "jump".into()],
        };
        let spec = SessionAuthoritySpec::RemoteAgent(super::super::RemoteAgentSpec {
            transport: RemoteTransportSpec::Ssh {
                user: params.user.clone(),
                host: params.host.clone(),
                port: params.port,
                identity_file: None,
                remote_path: Some("/proj".into()),
                extra_args: params.extra_args.clone(),
            },
            base_env: Vec::new(),
            window: true,
            label: Some("a name".into()),
            command: None,
            adopt_window: None,
        });
        assert_eq!(spec.machine(), Machine::from(&params));
        assert_ne!(spec.machine(), Machine::ThisComputer);
        assert_eq!(SessionAuthoritySpec::Local.machine(), Machine::ThisComputer);

        let ssh = |user: serde_json::Value| -> SessionAuthoritySpec {
            let transport = serde_json::json!({"kind": "ssh", "user": user, "host": "far"});
            let spec = serde_json::json!({"RemoteAgent": {"transport": transport}});
            serde_json::from_value(spec).unwrap()
        };
        assert_eq!(ssh("".into()), ssh(serde_json::Value::Null));
    }
}
