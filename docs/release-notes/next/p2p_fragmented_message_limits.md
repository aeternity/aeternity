* Peer messages that arrive in fragments are now limited in size. Sync data that
  the node asked for or agreed to serve (a generation, or the data of a mempool
  sync) may be up to the new `sync:max_sync_message_size` setting, 256 MiB by
  default. Any other message may be up to twice the maximum micro block size, and
  at least 1 MiB. A larger message is dropped without being stored, and the
  connection stays up. Before, a peer could make a node buffer a message of any
  size. If the node fails to fetch a generation larger than the setting, raise it.
* A peer is now disconnected if it sends fragments out of order, sends another
  message between the fragments of one, or takes more than 60 seconds to complete
  a fragmented message. Fragments that a new inbound peer sends before its first
  ping are dropped.
