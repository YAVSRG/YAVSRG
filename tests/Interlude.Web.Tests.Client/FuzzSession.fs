namespace Interlude.Web.Tests.Client

open System.Net.Security
open System.Net.Sockets
open System.Security.Authentication
open NetCoreServer
open Percyqaz.Common
open Prelude.Web

module FuzzSession =

    let ssl_context () =
        SslContext(
            SslProtocols.Tls12,
            ClientCertificateRequired = false,
            CertificateValidationCallback = RemoteCertificateValidationCallback(fun _ _ _ _ -> true)
        )

type FuzzSession(name: string, _handle_packet: Downstream -> unit) =
    inherit SslClient(FuzzSession.ssl_context(), System.Net.IPAddress.Parse("127.0.0.1"), 32767)

    //let buffer = ref Empty

    override this.OnDisconnected() : unit =
        Logging.Debug "Fuzz client (%s) disconnected" name

    override this.OnReceived(_data: byte array, _offset: int64, _size: int64) : unit = ()
    //try
    //    Buffer.handle (buffer, data, offset, size, Downstream.Read >> handle_packet)
    //with err ->
    //    Logging.Error "Internal error processing socket data: %O" err
    //    this.Disconnect() |> ignore

    override this.OnError(error: SocketError) : unit =
        Logging.Error "Fuzz session (%s) socket error: %O" name error

    member this.SendPacket(packet: Upstream) : unit =
        let packet_with_header = Buffer.packet_bytes(packet.Write())
        this.SendAsync(packet_with_header) |> ignore

    member this.SendRaw(bytes: byte array) : unit = this.SendAsync(bytes) |> ignore

type MalformedPacketsSession() =
    inherit FuzzSession("malformed_packet", ignore)

    override this.OnHandshaked() : unit =
        this.SendRaw([| 0x00uy; 0x01uy; 0x00uy; 14uy |])
