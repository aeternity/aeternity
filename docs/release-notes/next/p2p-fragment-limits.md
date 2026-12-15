* Fragmented peer messages are now bounded on the receiving side. The number of fragments of a message
  is capped by a size limit and the fragments have to arrive in order, and an unfinished message is
  dropped after 60 seconds. Two config options set the limits: `sync:max_message_size` (bytes, default
  64 MiB, minimum 1 MiB) for generation and tx pool sync responses to this node's own requests, and
  `sync:max_regular_message_size` (bytes, minimum 64 KiB) for every other message, which defaults to
  twice the maximum micro block size, at least 1 MiB. Peers following the existing protocol are not affected.
