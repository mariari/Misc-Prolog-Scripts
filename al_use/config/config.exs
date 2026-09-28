import Config

config :logger,
  level: :error,
  handle_otp_reports: false,
  handle_sasl_reports: false

config :al,
  transaction_programs: [:bootstrap, :package_system],
  package_channels: [
    {:builtin, {:priv, "packages"}},
    {:local, "src/al"}
  ],
  package_environment: [:jack, :window_manager]

# AL's own config/config.exs isn't loaded when AL is a dependency, and AL
# defaults both of these to []. Without edge providers no effect (file, HTTP,
# query, ...) has a handler -- e.g. Aguil's REPL evaluates through the query
# effect. Keep in sync with deps/al/config/config.exs.
config :al,
  natives: [
    {:tcp_socket, :encode_term, AL.ExternalTerm, :encode, 2},
    {:tcp_socket, :decode_term, AL.ExternalTerm, :decode, 2},
    {:string, :syntax_problem, AL.Syntax, :problem, 1}
  ],
  edge_providers: [
    AL.Edge.File,
    AL.Edge.HTTP,
    AL.Edge.Mailbox,
    AL.Edge.Audio,
    AL.Edge.TCP,
    AL.Edge.Branch,
    AL.Edge.Output,
    AL.Edge.Query,
    AL.Edge.Source
  ]

config :al, AL.MCP,
  enabled: true,
  ip: {127, 0, 0, 1},
  port: 3031
