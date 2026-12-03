* With the RocksDB backend's direct access (the default), state-tree lookups and single-record
  chain reads made outside a database transaction no longer open a RocksDB transaction of their
  own, nor write an empty record to the write-ahead log for each read. Such a read is now several
  times cheaper, more so under concurrent load, which speeds up top-of-chain state queries over
  the HTTP API (accounts, contracts, oracles, names), dry runs and micro block candidate building.
