---
template: "post"
tags: ["web3", "blockchain", "technology" ]
title: "My gripes with NFTs and Web3"
date: "2022-01-19"
meta: "My probelm with the blockchain ecosystem."
is_blog_post: true
---

During my short stint as a blockchain developer, I've learned a lot and have met amazing people.
While I acknowledge the skill and reverence of some developers in this domain,
I still stand by my opinion that blockchain technology is not the panacea it's made out to be.

Here's my gripes with the web3.

## The majority of crypto is shady, even for artists.

For every crypto project that has served a real purpose,
there's about ten more that were outed for being scams.

NFTs claim to be a revolution for artists and creators.
But what happens when someone makes an NFT out of stolen art?
Owing to a blockchain's immutable nature,
the thief now owns the art forever, even after they're found. 

Crypto evangelists will propose that artists mint an NFT out of their art before anyone else can.
I don't have to explain why this is a terrible idea.
Why should an artist **pay** to register an NFT on Flow, Ethereum, Solana, Monero, and countless other chains under the sun?

## NFT marketplaces are centralised and controlled.

The willingness to be free from institutional regulation and government censorship is at the fulcrum of the web3 movement.
Being able to trade assets without fearing a regulatory body sounds liberating. 
However, this promise is immediately undermined by a simple fact –  the marketplaces themselves are centralised and controlled.

NFT assets **can** be removed from [objkt](https://objkt.com/) and [opensea](https://opensea.io/), you **can** be banned from [coinbase](https://www.coinbase.com)
[Opensea even admits it](https://support.opensea.io/hc/en-us/articles/1500010625362-Why-are-my-items-and-collections-delisted-) themselves!
If you violate any of their vague "rules",
your NFT will be delisted from a supposedly "decentralised" and "uncensorable" marketplace:

- infringe on protected intellectual property,
- promote suicide or self-harm,
- incite hate or violence against others,
- degrade or dox another individual,
- otherwise violate our [terms of service](https://opensea.io/tos). 

But what constitutes "violence or hate against others"?
Whatever their definition is, one thing is abundantly clear – 
the people moderating this website control our access to it.
"Moderating" a decentralised and censor-proof system is an oxymoron.

### NFTs can be altered

Contrary to popular belief, the actual data represented by NFTs aren't stored on a blockchain.
i.e - the million dollar ape JPEG someone spent their life savings on is physically located somewhere *outside* Ethereum.
They're stored on a separate database which could be centralised (but generally isn't, like IPFS).
The blockchain itself only stores a URI to the resource in question (say `ipfs://foo/bar/orangutan.jpg`).

Look at Ethereum's [EIP-721](https://eips.ethereum.org/EIPS/eip-721) token standard.
Once you've made your way through the document, you'll realise there is **nothing** stopping a server
from serving different assets for the same URI depending on the client requesting it.
See [this NFT](https://moxie.org/2022/01/07/web3-first-impressions.html#making-an-nft) by Moxie Marlinspike as an example.

### Internet on the blockchain? 

On platforms like LinkedIn and Twitter, I've seen sordid claims of a "completely decentralized internet" based on blockchain.
That there will be no institutional control, and the governments' will be forced to relinquish their control of social media. 
The claim goes that this will be by virtue of a blockchain driven internet that runs on gas fees, and not ads.

It just isn't possible.
An ad-driven web, horrible as it is, is the one model that is known to work. 
People don't mind their data harvested if it means they can chat with their friends for free.
But they *will* mind paying for every message, every post, every like, and every tangential interaction they have on this web3 tinternet.

However, lets leave the human factors aside for a moment.
Let's imagine a world where humans willingly pay to post (and like) instagram selfies.
Even still, blockchain is incapable of supporting such an infrastructure.

Blockchains are *slow*.
They're simply inefficient when put up against traditional databases with decades behind them. 
Even worse is traditional scaling and optimization techniques do not apply to a blockchain.
The optimizations that do exist ([indexers](https://wiki.tezosagora.org/build/blockchain-indexers)) are centralized, and beat the whole point of web3.

A blockchain is a large append-only merkle tree that needs the computing power of a suburb to confirm a group of transactions,
and even then it can take minutes depending on the implementation.
For highly critical transactions,
you've to wait for 5-6 rounds of "confirmation" before gaining reasonable confidence for any operation.

Anyone who has actually studied this subject in appropriate detail would tell you it is impossible for such inefficient technology to withhold traffic on sites like reddit, discord, twitter, facebook, 4chan, youtube etc.

The more energy efficient consensus algorithms, like "Proof of Stake", have a yet another flaw.
They favor miners (called [bakers](https://wiki.tezosagora.org/learn/baking) on the Tezos chain) who own more coin.

