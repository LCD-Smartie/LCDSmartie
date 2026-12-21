using System.Buffers.Binary;
using System.Collections.Concurrent;
using System.Diagnostics;
using System.IO.MemoryMappedFiles;
using System.Net;
using System.Net.NetworkInformation;
using System.Net.Security;
using System.Net.Sockets;
using System.Runtime.InteropServices;
using System.Security.Authentication;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Text;
using System.Text.Json;

sealed record Settings(int Role, int Port, string Name, bool LocalOnly, string Code, string Ini, bool Renew = false);
sealed record Pairing(string Name, int Port, string[] Addresses, string Pin, string Token);
sealed record Announcement(string Name, int Port, string Address, string Pin);
sealed record Identity(string Pfx, string Password, string Token);
sealed record Status(string State, string Detail, string Code, int Clients, Announcement[] Sources,
    long FramesSent, long FramesReceived, long LastSentMs, long LastReceivedMs);
static class Program
{
    const int FrameSize = 3284, MapSize = 32768, SendOffset = 8, ReceiveOffset = 4096,
        StatusOffset = 8192, SettingsOffset = 24576, DiscoveryPort = 6090;
    static readonly IPAddress Group = IPAddress.Parse("239.255.60.88");
    static readonly JsonSerializerOptions Json = new() { PropertyNameCaseInsensitive = true };
    static MemoryMappedViewAccessor view = null!;
    static Settings settings = null!;
    static readonly ConcurrentDictionary<string, (Announcement Item, long Seen)> sources = new();
    static readonly object statusLock = new();
    static string state = "Starting", detail = "", code = "";
    static int clients;
    static long framesSent, framesReceived, lastSentAt, lastReceivedAt;
    static string profile = "";
    static readonly CancellationTokenSource stop = new();

    static async Task<int> Main(string[] args)
    {
        if (args.Length != 2 || !int.TryParse(args[1], out int parentId)) return 2;
        using var parent = Process.GetProcessById(parentId);
        using var map = MemoryMappedFile.OpenExisting(args[0], MemoryMappedFileRights.ReadWrite);
        using var accessor = map.CreateViewAccessor(0, MapSize);
        view = accessor;
        try
        {
            int length = view.ReadInt32(SettingsOffset);
            if (length <= 0 || length > MapSize - SettingsOffset - 4) return 2;
            byte[] bytes = new byte[length];
            view.ReadArray(SettingsOffset + 4, bytes, 0, length);
            settings = JsonSerializer.Deserialize<Settings>(bytes, Json) ?? throw new InvalidDataException("Missing settings");
            if (settings.Port is < 1 or > 65535 || settings.Role is < 1 or > 2) throw new InvalidDataException("Invalid role or port");
            profile = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "LCDSmartie", "RemoteDisplay",
                Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(Path.GetFullPath(settings.Ini).ToUpperInvariant()))));
            Directory.CreateDirectory(profile);
            var heartbeat = Task.Run(async () =>
            {
                while (!stop.IsCancellationRequested)
                {
                    if (parent.HasExited || view.ReadInt32(0) != 0) { stop.Cancel(); return; }
                    foreach (var item in sources)
                        if (Environment.TickCount64 - item.Value.Seen > 5000) sources.TryRemove(item.Key, out _);
                    PublishStatus();
                    await Task.Delay(250);
                }
            });
            try
            {
                if (settings.Role == 1) await Share(stop.Token);
                else await Receive(stop.Token);
            }
            finally { stop.Cancel(); await heartbeat; }
            return 0;
        }
        catch (OperationCanceledException) { return 0; }
        catch (Exception ex) { SetStatus("Error", ex.Message); await Task.Delay(200); return 1; }
    }

    static void SetStatus(string value, string message = "")
    {
        lock (statusLock) { state = value; detail = message; PublishStatus(); }
    }

    static void PublishStatus()
    {
        lock (statusLock)
        {
            long now = Environment.TickCount64;
            long sentAt = Interlocked.Read(ref lastSentAt), receivedAt = Interlocked.Read(ref lastReceivedAt);
            var status = new Status(state, detail, code, Volatile.Read(ref clients),
                sources.Values.Select(x => x.Item).OrderBy(x => x.Name).Take(32).ToArray(),
                Interlocked.Read(ref framesSent), Interlocked.Read(ref framesReceived),
                sentAt == 0 ? -1 : now - sentAt, receivedAt == 0 ? -1 : now - receivedAt);
            byte[] bytes = JsonSerializer.SerializeToUtf8Bytes(status);
            if (bytes.Length > 16384 - 8) return;
            int seq = view.ReadInt32(StatusOffset);
            view.Write(StatusOffset, seq + 1);
            Thread.MemoryBarrier();
            view.Write(StatusOffset + 4, bytes.Length);
            view.WriteArray(StatusOffset + 8, bytes, 0, bytes.Length);
            Thread.MemoryBarrier();
            view.Write(StatusOffset, seq + 2);
        }
    }

    static byte[]? ReadFrame(int offset, out int seq)
    {
        seq = view.ReadInt32(offset);
        if (seq == 0 || (seq & 1) != 0) return null;
        byte[] frame = new byte[FrameSize];
        Thread.MemoryBarrier();
        view.ReadArray(offset + 4, frame, 0, FrameSize);
        Thread.MemoryBarrier();
        return seq == view.ReadInt32(offset) && ValidFrame(frame) ? frame : null;
    }

    static void WriteFrame(byte[] frame)
    {
        int seq = view.ReadInt32(ReceiveOffset);
        view.Write(ReceiveOffset, seq + 1);
        Thread.MemoryBarrier();
        view.WriteArray(ReceiveOffset + 4, frame, 0, frame.Length);
        Thread.MemoryBarrier();
        view.Write(ReceiveOffset, seq + 2);
    }

    static bool ValidFrame(byte[] frame)
    {
        if (frame.Length != FrameSize) return false;
        int w = BinaryPrimitives.ReadInt32LittleEndian(frame), h = BinaryPrimitives.ReadInt32LittleEndian(frame.AsSpan(4));
        return w is >= 1 and <= 100 && h is >= 1 and <= 32 &&
            BinaryPrimitives.ReadInt32LittleEndian(frame.AsSpan(16)) is 0 or 1 &&
            frame.AsSpan(20, 64).ToArray().All(x => x <= 31);
    }

    static string[] Addresses() => NetworkInterface.GetAllNetworkInterfaces()
        .Where(n => n.OperationalStatus == OperationalStatus.Up)
        .SelectMany(n => n.GetIPProperties().UnicastAddresses)
        .Select(a => a.Address).Where(a => a.AddressFamily == AddressFamily.InterNetwork)
        .Select(a => a.ToString()).Where(a => a != "127.0.0.1").Distinct().Take(8).ToArray();

    static async Task Share(CancellationToken ct)
    {
        string identityPath = Path.Combine(profile, "identity.bin");
        Identity identity;
        if (File.Exists(identityPath))
            identity = JsonSerializer.Deserialize<Identity>(Unprotect(File.ReadAllBytes(identityPath)))!;
        else
        {
            using var rsa = RSA.Create(3072);
            var request = new CertificateRequest("CN=LCD Smartie Remote Display", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            request.CertificateExtensions.Add(new X509BasicConstraintsExtension(false, false, 0, true));
            request.CertificateExtensions.Add(new X509KeyUsageExtension(X509KeyUsageFlags.DigitalSignature | X509KeyUsageFlags.KeyEncipherment, true));
            request.CertificateExtensions.Add(new X509EnhancedKeyUsageExtension(new OidCollection { new("1.3.6.1.5.5.7.3.1") }, false));
            using var fresh = request.CreateSelfSigned(DateTimeOffset.UtcNow.AddDays(-1), DateTimeOffset.UtcNow.AddYears(5));
            string password = Convert.ToHexString(RandomNumberGenerator.GetBytes(32));
            identity = new Identity(Convert.ToBase64String(fresh.Export(X509ContentType.Pfx, password)), password,
                Convert.ToHexString(RandomNumberGenerator.GetBytes(32)));
            SaveProtected(identityPath, JsonSerializer.SerializeToUtf8Bytes(identity));
        }
        if (settings.Renew)
        {
            identity = identity with { Token = Convert.ToHexString(RandomNumberGenerator.GetBytes(32)) };
            SaveProtected(identityPath, JsonSerializer.SerializeToUtf8Bytes(identity));
        }
        using var cert = X509CertificateLoader.LoadPkcs12(Convert.FromBase64String(identity.Pfx), identity.Password,
            X509KeyStorageFlags.UserKeySet);
        string pin = Convert.ToHexString(cert.GetCertHash(HashAlgorithmName.SHA256));
        var listener = new TcpListener(settings.LocalOnly ? IPAddress.Loopback : IPAddress.Any, settings.Port);
        listener.Start(16);
        RefreshCode(pin, identity.Token);
        SetStatus("Sharing", settings.LocalOnly ? $"This computer only, port {settings.Port}" : $"Listening on TCP {settings.Port}; discovery UDP {DiscoveryPort}");
        var advertising = Advertise(pin, identity.Token, ct);
        var tasks = new List<Task>();
        using var capacity = new SemaphoreSlim(12);
        try
        {
            while (!ct.IsCancellationRequested)
            {
                var socket = await listener.AcceptTcpClientAsync(ct);
                if (!capacity.Wait(0)) { socket.Dispose(); continue; }
                tasks.RemoveAll(t => t.IsCompleted);
                tasks.Add(Task.Run(async () =>
                {
                    try { await Serve(socket, cert, identity.Token, ct); }
                    catch (Exception) when (!ct.IsCancellationRequested) { }
                    finally { socket.Dispose(); capacity.Release(); }
                }));
            }
        }
        finally
        {
            listener.Stop();
            stop.Cancel();
            try { await Task.WhenAll(tasks); } catch { }
            try { await advertising; } catch { }
        }
    }

    static async Task Serve(TcpClient socket, X509Certificate2 certificate, string token, CancellationToken ct)
    {
        socket.NoDelay = true;
        using var tls = new SslStream(socket.GetStream());
        using (var handshake = CancellationTokenSource.CreateLinkedTokenSource(ct))
        {
            handshake.CancelAfter(5000);
            await tls.AuthenticateAsServerAsync(new SslServerAuthenticationOptions {
                ServerCertificate = certificate, EnabledSslProtocols = SslProtocols.Tls12 | SslProtocols.Tls13
            }, handshake.Token);
            byte[] auth = new byte[36];
            await tls.ReadExactlyAsync(auth, handshake.Token);
            if (!auth.AsSpan(0, 4).SequenceEqual("SMR1"u8) ||
                !CryptographicOperations.FixedTimeEquals(auth.AsSpan(4), Convert.FromHexString(token)))
            {
                await tls.WriteAsync(new byte[] { 0 }, handshake.Token);
                return;
            }
            await tls.WriteAsync(new byte[] { 1 }, handshake.Token);
        }
        Interlocked.Increment(ref clients);
        try
        {
            int lastSeq = 0;
            long lastSend = 0;
            while (!ct.IsCancellationRequested)
            {
                var frame = ReadFrame(SendOffset, out int seq);
                long now = Environment.TickCount64;
                if (frame != null && (seq != lastSeq || now - lastSend >= 1000))
                {
                    using var timeout = CancellationTokenSource.CreateLinkedTokenSource(ct);
                    timeout.CancelAfter(3000);
                    await tls.WriteAsync(frame, timeout.Token);
                    Interlocked.Increment(ref framesSent);
                    Interlocked.Exchange(ref lastSentAt, Environment.TickCount64);
                    lastSeq = seq;
                    lastSend = now;
                }
                await Task.Delay(20, ct);
            }
        }
        finally { Interlocked.Decrement(ref clients); }
    }

    static void RefreshCode(string pin, string token)
    {
        string[] addresses = settings.LocalOnly ? ["127.0.0.1"] : Addresses().Append("127.0.0.1").ToArray();
        lock (statusLock)
            code = "SMARTIE1." + Convert.ToBase64String(JsonSerializer.SerializeToUtf8Bytes(new Pairing(settings.Name, settings.Port, addresses, pin, token)));
    }

    static async Task Advertise(string pin, string token, CancellationToken ct)
    {
        while (!ct.IsCancellationRequested)
        {
            RefreshCode(pin, token);
            foreach (string address in (settings.LocalOnly ? new[] { "127.0.0.1" } : Addresses().Append("127.0.0.1")))
            {
                try
                {
                    using var udp = new UdpClient(new IPEndPoint(IPAddress.Parse(address), 0));
                    udp.Client.SetSocketOption(SocketOptionLevel.IP, SocketOptionName.MulticastInterface, IPAddress.Parse(address).GetAddressBytes());
                    udp.Ttl = 1;
                    udp.MulticastLoopback = true;
                    byte[] data = JsonSerializer.SerializeToUtf8Bytes(new Announcement(settings.Name, settings.Port, address, pin));
                    await udp.SendAsync(data, new IPEndPoint(Group, DiscoveryPort), ct);
                }
                catch (Exception) when (!ct.IsCancellationRequested) { }
            }
            await Task.Delay(1000, ct);
        }
    }

    static async Task Discover(CancellationToken ct)
    {
        try
        {
            using var udp = new UdpClient(AddressFamily.InterNetwork);
            udp.Client.ExclusiveAddressUse = false;
            udp.Client.SetSocketOption(SocketOptionLevel.Socket, SocketOptionName.ReuseAddress, true);
            udp.Client.Bind(new IPEndPoint(IPAddress.Any, DiscoveryPort));
            foreach (string address in Addresses().Append("127.0.0.1"))
                try { udp.JoinMulticastGroup(Group, IPAddress.Parse(address)); } catch (SocketException) { }
            while (!ct.IsCancellationRequested)
            {
                var packet = await udp.ReceiveAsync(ct);
                if (packet.Buffer.Length > 2048) continue;
                try
                {
                    var item = JsonSerializer.Deserialize<Announcement>(packet.Buffer, Json);
                    if (item == null || item.Name.Length > 100 || item.Port is < 1 or > 65535 ||
                        item.Pin.Length != 64 || !item.Pin.All(Uri.IsHexDigit)) continue;
                    // Accept the sender's network address, never an address supplied in the packet.
                    item = item with { Address = packet.RemoteEndPoint.Address.ToString() };
                    if (sources.Count < 64 || sources.ContainsKey(item.Pin))
                        sources[item.Pin] = (item, Environment.TickCount64);
                }
                catch (Exception) { }
            }
        }
        catch (OperationCanceledException) { }
        catch (Exception ex) { lock (statusLock) detail = "Discovery unavailable: " + ex.Message; }
    }

    static Pairing ParseCode(string text)
    {
        if (!text.StartsWith("SMARTIE1.", StringComparison.Ordinal) || text.Length > 4096)
            throw new InvalidDataException("Invalid connection code. Copy a new code from the source.");
        var p = JsonSerializer.Deserialize<Pairing>(Convert.FromBase64String(text[9..]), Json)!;
        if (p.Port is < 1 or > 65535 || p.Pin.Length != 64 || p.Token.Length != 64 ||
            !p.Pin.All(Uri.IsHexDigit) || !p.Token.All(Uri.IsHexDigit) || p.Addresses.Length is < 1 or > 16 ||
            p.Addresses.Any(a => !IPAddress.TryParse(a, out var ip) || ip.AddressFamily != AddressFamily.InterNetwork))
            throw new InvalidDataException("Invalid connection code.");
        return p;
    }

    static async Task Receive(CancellationToken ct)
    {
        var discovery = Discover(ct);
        string peerPath = Path.Combine(profile, "peer.bin");
        string input = settings.Code.Trim();
        if (input.Length == 0 && File.Exists(peerPath)) input = Encoding.UTF8.GetString(Unprotect(File.ReadAllBytes(peerPath)));
        if (input.Length == 0)
        {
            SetStatus("Waiting for pairing", "Find a source and paste its connection code.");
            await Task.Delay(Timeout.Infinite, ct);
            return;
        }
        Pairing pair = ParseCode(input);
        while (!ct.IsCancellationRequested)
        {
            string lastError = "No reachable address";
            bool rejected = false;
            var endpoints = new List<(string Address, int Port)>();
            if (sources.TryGetValue(pair.Pin, out var found)) endpoints.Add((found.Item.Address, found.Item.Port));
            endpoints.AddRange(pair.Addresses.Select(address => (address, pair.Port)));
            foreach (var endpoint in endpoints.Distinct())
            {
                string address = endpoint.Address;
                int port = endpoint.Port;
                try
                {
                    SetStatus("Connecting", $"{pair.Name} at {address}:{port}");
                    using var client = new TcpClient(AddressFamily.InterNetwork);
                    using var connect = CancellationTokenSource.CreateLinkedTokenSource(ct);
                    connect.CancelAfter(4000);
                    await client.ConnectAsync(address, port, connect.Token);
                    client.NoDelay = true;
                    using var tls = new SslStream(client.GetStream(), false, (_, cert, _, _) =>
                        cert != null && CryptographicOperations.FixedTimeEquals(cert.GetCertHash(HashAlgorithmName.SHA256), Convert.FromHexString(pair.Pin)));
                    await tls.AuthenticateAsClientAsync(new SslClientAuthenticationOptions {
                        TargetHost = "LCD Smartie Remote Display", EnabledSslProtocols = SslProtocols.Tls12 | SslProtocols.Tls13
                    }, connect.Token);
                    byte[] auth = new byte[36];
                    "SMR1"u8.CopyTo(auth);
                    Convert.FromHexString(pair.Token).CopyTo(auth, 4);
                    await tls.WriteAsync(auth, connect.Token);
                    byte[] ack = new byte[1];
                    await tls.ReadExactlyAsync(ack, connect.Token);
                    if (ack[0] != 1) throw new AuthenticationException("Pairing rejected. Copy the current connection code from the source.");
                    if (settings.Code.Length > 0) SaveProtected(peerPath, Encoding.UTF8.GetBytes(input));
                    SetStatus("Connected", $"{pair.Name} at {address}:{port}");
                    while (!ct.IsCancellationRequested)
                    {
                        byte[] frame = new byte[FrameSize];
                        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(ct);
                        timeout.CancelAfter(4000);
                        await tls.ReadExactlyAsync(frame, timeout.Token);
                        if (!ValidFrame(frame)) throw new InvalidDataException("Invalid display frame");
                        WriteFrame(frame);
                        Interlocked.Increment(ref framesReceived);
                        Interlocked.Exchange(ref lastReceivedAt, Environment.TickCount64);
                    }
                }
                catch (OperationCanceledException) when (ct.IsCancellationRequested) { return; }
                catch (AuthenticationException ex) when (ex.Message.StartsWith("Pairing rejected", StringComparison.Ordinal))
                {
                    lastError = ex.Message;
                    rejected = true;
                    break;
                }
                catch (Exception ex) { lastError = ex is OperationCanceledException ? "Connection timed out" : ex.Message; }
            }
            SetStatus(rejected ? "Pairing rejected" : "Reconnecting", lastError);
            await Task.Delay(1500, ct);
        }
        await discovery;
    }

    // DPAPI protects pairing secrets and private keys under the Windows user account.
    [StructLayout(LayoutKind.Sequential)] struct Blob { public int Length; public IntPtr Data; }
    [DllImport("crypt32.dll", SetLastError = true)]
    static extern bool CryptProtectData(ref Blob input, IntPtr description, IntPtr entropy, IntPtr reserved, IntPtr prompt, uint flags, out Blob output);
    [DllImport("crypt32.dll", SetLastError = true)]
    static extern bool CryptUnprotectData(ref Blob input, IntPtr description, IntPtr entropy, IntPtr reserved, IntPtr prompt, uint flags, out Blob output);
    [DllImport("kernel32.dll")] static extern IntPtr LocalFree(IntPtr pointer);
    static byte[] Protect(byte[] bytes) => Crypt(bytes, true);
    static byte[] Unprotect(byte[] bytes) => Crypt(bytes, false);
    static byte[] Crypt(byte[] bytes, bool protect)
    {
        var input = new Blob { Length = bytes.Length, Data = Marshal.AllocHGlobal(bytes.Length) };
        Blob output = default;
        try
        {
            Marshal.Copy(bytes, 0, input.Data, bytes.Length);
            bool ok = protect ? CryptProtectData(ref input, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, 1, out output)
                : CryptUnprotectData(ref input, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, 1, out output);
            if (!ok) throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
            byte[] result = new byte[output.Length];
            Marshal.Copy(output.Data, result, 0, result.Length);
            return result;
        }
        finally { Marshal.FreeHGlobal(input.Data); if (output.Data != IntPtr.Zero) LocalFree(output.Data); }
    }
    static void SaveProtected(string path, byte[] bytes)
    {
        string temp = path + "." + Guid.NewGuid().ToString("N") + ".tmp";
        try { File.WriteAllBytes(temp, Protect(bytes)); File.Move(temp, path, true); }
        finally { if (File.Exists(temp)) File.Delete(temp); }
    }
}
