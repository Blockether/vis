//! The driver process dials the gateway.
use std::{
    io::{self, Read, Write},
    net::{Ipv4Addr, TcpStream},
};

/// The one-use capability arrives on inherited stdin, not in command lines or child environments.
pub fn connect() -> anyhow::Result<TcpStream> {
    let port = std::env::var(vis_lang::Var::RustReplPort)?.parse::<u16>()?;
    let mut secret = [0; 32];
    io::stdin().read_exact(&mut secret)?;
    let mut stream = TcpStream::connect((Ipv4Addr::LOCALHOST, port))?;
    stream.set_nodelay(true)?;
    stream.write_all(&secret)?;
    Ok(stream)
}
