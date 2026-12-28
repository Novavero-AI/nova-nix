# The release that the service says it is, in the greeting that the daemon's
# protocol begins with.
function Read-ServiceRelease {
  $pipe = [IO.Pipes.NamedPipeClientStream]::new('.', 'nova-nix-daemon', 'InOut', 'None', 'Identification')
  try {
    $pipe.Connect(10000)
    $writer = [IO.BinaryWriter]::new($pipe)
    $reader = [IO.BinaryReader]::new($pipe)
    $writer.Write([uint64]0x6e697863)
    if ($reader.ReadUInt64() -ne 0x6478696f) { throw 'the service does not speak the protocol of a daemon' }
    [void]$reader.ReadUInt64()
    # Version 1.35 of the protocol, no processor to run on and no reserved space.
    foreach ($word in 0x123, 0, 0) { $writer.Write([uint64]$word) }
    [Text.Encoding]::UTF8.GetString($reader.ReadBytes($reader.ReadUInt64()))
  } finally {
    $pipe.Dispose()
  }
}
