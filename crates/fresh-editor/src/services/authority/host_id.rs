//! Which host a backend reaches, and which machine its files are on: what is
//! compared to tell two backends apart. Never a label or a connection's
//! display string, which two hosts can share.

use super::{AuthorityPayload, FilesystemSpec, RemoteTransportSpec, SessionAuthoritySpec};
use crate::services::remote::{ConnectionParams, KubeTarget};

/// The machine a backend's files are on. The same path on two machines names
/// two files.
///
/// A machine is what its connection was asked for. Two ways to ask for one
/// host (`far`, `me@far`) are two machines: nothing here knows they are one,
/// and taking two for one would write one's file over the other's.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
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
    /// Whatever machine the workspace server at this address is on.
    WorkspaceServer {
        addr: String,
    },
}

/// The host a backend's programs run on. Two workspaces at one folder are
/// one only on the same host.
#[derive(Debug, Clone, PartialEq)]
pub enum HostId {
    /// Programs run where the files are.
    Machine(Machine),
    /// A backend a plugin installed (a container): all it was installed with.
    Plugin(Box<AuthorityPayload>),
    /// The remote agent run on this computer, without `ssh`.
    LocalAgent,
}

impl HostId {
    pub const THIS_COMPUTER: HostId = HostId::Machine(Machine::ThisComputer);

    /// The machine its files are on.
    pub fn machine(&self) -> Machine {
        match self {
            HostId::Machine(machine) => machine.clone(),
            HostId::Plugin(payload) => match payload.filesystem {
                FilesystemSpec::Local => Machine::ThisComputer,
            },
            HostId::LocalAgent => Machine::ThisComputer,
        }
    }

    /// Whether a window whose backend reaches this host takes up the
    /// workspace kept for it as one on `kept`, starting the agents it keeps:
    /// on that host, or on a plugin's backend for the same files, which the
    /// plugin gives the window as the one its workspace runs on (a container
    /// built again is another container). Never on this computer for a
    /// container's, nor on another machine.
    pub fn takes_up(&self, kept: &HostId) -> bool {
        match self {
            HostId::Plugin(_) => self.machine() == kept.machine(),
            HostId::Machine(_) | HostId::LocalAgent => self == kept,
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

impl SessionAuthoritySpec {
    /// The host the backend built from this reaches: the
    /// [`Authority::host`](super::Authority::host) it gets.
    pub fn host(&self) -> HostId {
        match self {
            Self::Local => HostId::THIS_COMPUTER,
            Self::Plugin(payload) => HostId::Plugin(Box::new(payload.clone())),
            Self::RemoteAgent(agent) => HostId::Machine(match &agent.transport {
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
            }),
        }
    }
}

/// As the user names it, for a message.
impl std::fmt::Display for Machine {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Machine::ThisComputer => f.write_str(&fresh_i18n::t!("buffer.this_computer")),
            Machine::Ssh {
                user, host, port, ..
            } => {
                if let Some(user) = user {
                    write!(f, "{user}@")?;
                }
                f.write_str(host)?;
                port.map_or(Ok(()), |port| write!(f, ":{port}"))
            }
            Machine::Kube { namespace, pod, .. } => write!(f, "{namespace}/{pod}"),
            Machine::WorkspaceServer { addr } => f.write_str(addr),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The identity of a backend is the one its kept spec has.
    #[test]
    fn a_backend_and_its_spec_name_one_host() {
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
        assert_eq!(spec.host(), HostId::Machine(Machine::from(&params)));
        assert_ne!(spec.host(), HostId::THIS_COMPUTER);
        assert_eq!(SessionAuthoritySpec::Local.host(), HostId::THIS_COMPUTER);
    }
}
