// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "../base/template_func.h"
#include "../range/meta.h"
#include "../container/cont_reserve.h"

namespace tc {
	namespace no_adl {
		struct [[nodiscard]] file_failure {};
	}
	using no_adl::file_failure;

	namespace on_incomplete_read_default {
		template<typename ReadFile>
		constexpr auto on_incomplete_read_impl(ReadFile&) THROW(tc::file_failure) {
			throw tc::file_failure();
		}
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(on_incomplete_read)

	template<typename ReadFile>
	void read(ReadFile&& readfile, void* pv, std::size_t const cb) MAYTHROW {
		if ( readfile.try_read(pv, cb) /*MAYTHROW*/ < cb ) {
			tc::on_incomplete_read(readfile); // MAYTHROW
			_ASSERTFALSE;
		}
	}

	template<typename T, typename ReadFile>
	T read(ReadFile&& readfile) MAYTHROW {
		static_assert(std::is_trivially_copyable<T>::value);
		T t;
		tc::read(tc_move_if_owned(readfile), std::addressof(t), sizeof(T)); // MAYTHROW
		return t;
	}
	
	template<typename Cont, typename ReadFile, typename N>
	Cont read_container(ReadFile&& readfile, N const n) MAYTHROW {
		Cont cont;
		static_assert(std::is_trivially_copyable<tc::range_value_t<decltype((cont))>>::value);
		tc::cont_extend(cont, n, boost::container::default_init); /*leave fundamental Value uninitialized*/
		tc::read(tc_move_if_owned(readfile), tc::ptr_begin(cont), n * sizeof(tc::range_value_t<decltype((cont))>)); // MAYTHROW
		return cont;
	}

	namespace no_adl {
		template<typename Rng>
		struct readmemory /*: tc::nonmovable because of m_it*/ {
			using iterator=unsigned char const*;
		private:
			tc::reference_or_value<Rng> m_rng;
			iterator m_it;

			// Only one form of exception handling permitted per function, cannot throw tc::file_failure in internal_try_read(...)
			bool internal_try_read(void* pv, std::size_t const cb) const& noexcept {
#ifdef TC_WIN
				__try {
#endif
					std::memcpy(pv, m_it, cb);
					return true;
#ifdef TC_WIN
				} __except (GetExceptionCode() == EXCEPTION_IN_PAGE_ERROR ? EXCEPTION_EXECUTE_HANDLER : EXCEPTION_CONTINUE_SEARCH) {
					return false;
				}
#endif
			}

		public:
			iterator begin() const& noexcept {
				return tc::ptr_begin(*m_rng);
			}

			iterator end() const& noexcept {
				return tc::ptr_end(*m_rng);
			}

			readmemory() noexcept=default;

			explicit readmemory(tc::aggregate_tag_t, Rng&& rng) noexcept
			: m_rng(tc::aggregate_tag, tc_move_if_owned(rng))
			, m_it(begin())
			{}

			std::size_t try_read(void* pv, std::size_t const cb) /*no &*/ THROW(tc::file_failure) {
				if (end() <= m_it) return 0;
				auto itNext = m_it;
				auto cbRead = tc::advance_forward_bounded(itNext, cb, end());
				if (!internal_try_read(pv, cbRead)) throw tc::file_failure();
				m_it = itNext;
				return cbRead;
			}

			void seek(std::streamsize const cb, std::ios_base::seekdir const dir = std::ios_base::beg) & noexcept {
				m_it = [&]() noexcept {
					switch_no_default(dir) {
						case std::ios_base::beg: return begin();
						case std::ios_base::cur: return m_it;
						case std::ios_base::end: return end();
					}
				}() + cb;
				_ASSERT(begin() <= m_it); 
				// seeking beyond the end of the file is not prohibited
			}

			std::size_t tell() const& noexcept {
				return m_it-begin();
			}

			std::size_t total_size() const& noexcept {
				return tc::size(*m_rng);
			}

			template<typename T>
			tc::span<T const> read_span(std::size_t const n) & THROW(tc::file_failure) {
				if(total_size()<tell()+sizeof(T)*n) throw tc::file_failure();
				auto const rng = tc::counted(reinterpret_cast<T const*>(m_it), n);
				m_it+=sizeof(T)*n;
				return rng;
			}
		};
		template<typename Rng>
		readmemory(tc::aggregate_tag_t, Rng&&) -> readmemory<Rng>;
	}
	using no_adl::readmemory;
}
