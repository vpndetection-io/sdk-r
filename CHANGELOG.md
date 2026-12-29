# Changelog

What each release changed for you, newest first. Each line is a commit's summary, linked to its full description and diff.

## 1.0.2 - unreleased

### Fixes

- Refuse a base URL that is not valid text, without printing its login ([`ccf3fc5`](https://github.com/vpndetection-io/sdk-r/commit/ccf3fc574d71216e8bbc1f105664fe0e8f878947))
- Printing a client leaves out a login in its base URL ([`ee78ef8`](https://github.com/vpndetection-io/sdk-r/commit/ee78ef89fa12f6dfcfb438de5ec39e9130caf444))
- Refuse a base URL with an @ past its host, so the key is not sent elsewhere ([`0122349`](https://github.com/vpndetection-io/sdk-r/commit/012234947f155aadc11a02a08dc2b083a6cb7d44))
- Keep over-long batch lines from failing the addresses sent with them ([`e5819ad`](https://github.com/vpndetection-io/sdk-r/commit/e5819ad3b5d9dc034bf104e4c1f4519ca38b5d82))

## 1.0.1 - 2026-12-25

### Fixes

- Give a blank line in a batch its own error, not fail the whole batch ([`8ac4688`](https://github.com/vpndetection-io/sdk-r/commit/8ac46883062101203585d2c3c6efbbc8fb9471d5))
- Refuse a lookup of text that is no IP address ([`d3a63a3`](https://github.com/vpndetection-io/sdk-r/commit/d3a63a32f9c7ac24c66822b0135088181ba7992d))
- Cache: one entry for every spelling of an IPv6 address ([`74b07e3`](https://github.com/vpndetection-io/sdk-r/commit/74b07e3d566382b9a790f72d7d71fc879e36627f))
- Answer a zoned bogon under the address as you passed it ([`93ebdb2`](https://github.com/vpndetection-io/sdk-r/commit/93ebdb296158d7ed00b80786647fa9bceb991e0c))
- Answer a reserved address with is_ispproxy and ispproxy ([`e8581ad`](https://github.com/vpndetection-io/sdk-r/commit/e8581ad0ac29ac21d1c5f785c31493da2cfe5cc9))
- Read a prefix with a zone, or a stray colon, as no address ([`fe7e761`](https://github.com/vpndetection-io/sdk-r/commit/fe7e761f533f440217a3d105419684d59ea45e15))

## 1.0.0 - 2026-11-19

### Features

- Look up an address, a batch, your own address and your plan ([`a8d67dc`](https://github.com/vpndetection-io/sdk-r/commit/a8d67dc52aedc4c99eb75f96190c27176b861215))
