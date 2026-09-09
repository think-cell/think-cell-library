// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "serialize.h"

namespace tc {
	namespace no_adl {
		template<typename Format, typename Sink>
		struct compress_range_sink /*not final*/ {
			static_assert(tc::decayed<Sink>);
			using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
		
			Sink m_sink;
			typename Format::stream& m_strm;
		
			void chunk(tc::span<unsigned char const> rng) const& MAYTHROW { // throws in case of error, assumes successful writes are always full writes
				if (!tc::empty(rng)) {
					tc::assign(m_strm.avail_in, tc::size(rng));
					m_strm.next_in = tc::as_mutable_ptr(tc::ptr_begin(rng));
					ProcessChunk(false); // MAYTHROW
				}
			}

			template<std::same_as<unsigned char> S>
			void operator()(S byte) const& return_MAYTHROW(
				chunk(tc::single(byte)) // MAYTHROW
			)

			void flush() const& MAYTHROW {
				m_strm.avail_in = 0;
				m_strm.next_in = nullptr;
				ProcessChunk(true); // MAYTHROW
			}

		private:
			void ProcessChunk(bool const bFinish) const& MAYTHROW {
				do {
					unsigned char abyteChunk[4096];
					m_strm.avail_out = sizeof(abyteChunk);
					m_strm.next_out = abyteChunk;

					Format::compress_chunk(m_strm, bFinish);

					tc::for_each(tc::begin_next<tc::return_take>(abyteChunk, sizeof(abyteChunk) - m_strm.avail_out), m_sink); // MAYTHROW

				// if the stream ends exactly at the last byte of the buffer, there will be one superfluous call to deflate() with 0 == avail_in.
				// This is the intended usage. There's special case code in deflate() that makes it return Z_OK from that call.
				} while (0 == m_strm.avail_out);
			}
		};

		template<typename Format, typename Rng>
		struct [[nodiscard]] compress_range_adaptor final {
		private:
			tc::reference_or_value<Rng> m_baserng;
			
		public:
			constexpr compress_range_adaptor(tc::aggregate_tag_t, Rng&& rng) noexcept
				: m_baserng(tc::aggregate_tag, tc_move_if_owned(rng))
			{}

			template<typename Sink>
			void operator()(Sink sink) const& MAYTHROW {
				typename Format::stream strm{};
				Format::compress_init(strm);
				tc_scope_exit {
					Format::compress_end(strm);
				};
				compress_range_sink<Format, Sink> compressrangesink{tc_move(sink), strm};
				tc::for_each(*m_baserng, compressrangesink); // MAYTHROW
				compressrangesink.flush(); // MAYTHROW
			}
		};
	}

	template<typename Format, typename Rng> requires std::same_as<tc::range_value_t<Rng>, unsigned char>
	[[nodiscard]] constexpr auto compress_range(Rng&& rng) noexcept {
		return tc::no_adl::compress_range_adaptor<Format, Rng>(tc::aggregate_tag, tc_move_if_owned(rng));
	}

	namespace no_adl {
		template<typename Format, typename Reader>
		struct decompress_reader : tc::nonmovable {
		private:
			Reader& m_reader;

			typename Format::stream m_strm; // not movable (m_strm.state->strm == &m_strm)
			TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR(bool, m_bEOI, false); // note that m_bEOI may be still false if a try_read operation exhausts the output buffer at precisely the end of the stream. In this case, the next try_read will set it to true and return 0.
			unsigned char m_abyteInChunk[1024];

		public:
			decompress_reader(tc::read_tag_t, Reader& reader) THROW(tc::file_failure)
				: m_reader(reader)
				, m_strm{}
			{
				if constexpr (tc::has_mem_fn_versioned_read<Reader>) {
					// skip over potential data written by future versions before opening zip stream
					reader.versioned_skip(); // THROW(tc::file_failure)
				}
				Format::decompress_init(m_strm);
			}

			~decompress_reader() {
				Format::decompress_end(m_strm);
			}

			template<typename T>
			T try_read(void* pv, T cbyte) /*no &*/ MAYTHROW {
				if (0 < cbyte) { // inflate returns error if avail_out is 0
					tc::assign(m_strm.avail_out, cbyte);
					m_strm.next_out = reinterpret_cast<unsigned char*>(pv);
					while (0 < m_strm.avail_out && !m_bEOI) { // MAYTHROW
						if (0 == m_strm.avail_in) {
							m_strm.next_in = m_abyteInChunk;
							tc::assign(m_strm.avail_in, m_reader.try_read(m_abyteInChunk, sizeof(m_abyteInChunk))); // MAYTHROW
							if(0==m_strm.avail_in) {
								throw tc::file_failure();
							}
						};
						if (!Format::decompress_chunk(m_strm)) { // THROW(tc::file_failure)
							VERIFYPRED(m_bEOI, !_) = true;
							// Fixup file pointer, so subsequent read operation continues at end of stream
							// Looking at the source code, it seems that inflateEnd does not touch avail_in.
							m_reader.seek(-tc::make<std::streamoff>(m_strm.avail_in), std::ios_base::cur); // MAYTHROW
						}
					}
					return cbyte - tc::make<T>(m_strm.avail_out);
				} else {
					return 0;
				}
			}

			void seek(std::streamoff cb, std::ios_base::seekdir dir = std::ios_base::beg) & THROW(tc::file_failure) {
				throw tc::file_failure(); // stream_pos not supported yet
			}
			std::streamoff tell() const& THROW(tc::file_failure) {
				throw tc::file_failure(); // stream_pos not supported yet
			}
		};
	}
	using no_adl::decompress_reader;
}
