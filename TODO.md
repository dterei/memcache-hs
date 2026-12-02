## ToDo

Bugs and planned changes are tracked in the
[issues](https://github.com/dterei/memcache-hs/issues).

Optional:

- Typeclass abstracting key and values
- MonadIO?
- Safe Haskell
- Differentiate between two expiration modes?
- Simpler interface?
- Configurable fail-over mode

Performance:

- System.Timeout forks a thread per server request on the non-threaded RTS and
  on Windows; consider a shared timer.

Nice-to-have:

- Built-in modulo sharding (custom routing works through `optsGetServerForKey`)
- Server weights
- Asynchronous support?
- Server error handling mode where we return misses and ignore sets

Maybe:

- Automatic encoding and decoding of Haskell data types (using flags?)
