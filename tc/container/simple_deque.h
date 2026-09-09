// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../range/range_adaptor.h"
#include "../algorithm/algorithm.h"
#include "../interval.h"

namespace tc {
	namespace ranges {
#ifdef __GNUC__ // workaround gcc bug: https://gcc.gnu.org/bugzilla/show_bug.cgi?id=101587
		namespace detail {
			template< class I >
			concept no_throw_input_iterator =
				std::input_iterator<I> &&
				std::is_lvalue_reference_v<std::iter_reference_t<I>> &&
				std::same_as<std::remove_cvref_t<std::iter_reference_t<I>>, std::iter_value_t<I>>;

			template< class S, class I >
			concept no_throw_sentinel_for = std::sentinel_for<S, I>;

			template< class I >
			concept no_throw_forward_iterator =
				no_throw_input_iterator<I> &&
				std::forward_iterator<I> &&
				no_throw_sentinel_for<I, I>;

			template< class R >
			concept no_throw_input_range =
				std::ranges::range<R> &&
				no_throw_input_iterator<std::ranges::iterator_t<R>> &&
				no_throw_sentinel_for<std::ranges::sentinel_t<R>, std::ranges::iterator_t<R>>;

			template< class R >
			concept no_throw_forward_range =
				no_throw_input_range<R> &&
				no_throw_forward_iterator<std::ranges::iterator_t<R>>;
		}
		struct uninitialized_copy_fn
		{
			template<std::input_iterator I, std::sentinel_for<I> S1,
				tc::ranges::detail::no_throw_forward_iterator O, tc::ranges::detail::no_throw_sentinel_for<O> S2>
				requires std::constructible_from<std::iter_value_t<O>, std::iter_reference_t<I>>
			constexpr std::ranges::uninitialized_copy_result<I, O>
				operator()(I ifirst, S1 ilast, O ofirst, S2 olast) const
			{
				O current{ofirst};
				try
				{
					for(; !(ifirst == ilast or current == olast); ++ifirst, ++current)
						std::ranges::construct_at(std::addressof(*current), *ifirst);
					return {std::move(ifirst), std::move(current)};
				} catch(...) // rollback: destroy constructed elements
				{
					for(; ofirst != current; ++ofirst)
						std::ranges::destroy_at(std::addressof(*ofirst));
					throw;
				}
			}

			template<std::ranges::input_range IR, tc::ranges::detail::no_throw_forward_range OR>
				requires std::constructible_from<std::ranges::range_value_t<OR>, std::ranges::range_reference_t<IR>>
			constexpr std::ranges::uninitialized_copy_result<std::ranges::borrowed_iterator_t<IR>, std::ranges::borrowed_iterator_t<OR>>
				operator()(IR&& in_range, OR&& out_range) const
			{
				return (*this)(std::ranges::begin(in_range), std::ranges::end(in_range),
							   std::ranges::begin(out_range), std::ranges::end(out_range));
			}
		};

		inline constexpr uninitialized_copy_fn uninitialized_copy{};
#else
		using std::ranges::uninitialized_copy;
#endif
	}
	namespace simple_deque_adl {
		// Inside element ctors, the element is already in the container.
		// Inside element dtors, the element is already removed from the container.
		// Inside element dtors, other, not yet destroyed elements may also be no longer
		// in the container, or the container may be empty.
		//
		// Only the copy ctor is self-assignment-aware. During assignment or append of any other range,
		// accessing the container as a source is UB, because any guarantee would be incompatible with
		// the guarantees above, which are deemed more useful.

		template<typename T, typename Alloc=std::allocator<T> >
		struct simple_deque : tc::range_iterator_from_index<
			simple_deque<T,Alloc>,
			typename std::allocator_traits<Alloc>::pointer
		> {
		private:
			TC_DEFINE_THIS_TYPE;

		public:
			using typename simple_deque::range_iterator_from_index::tc_index;
			// allocator_traits<Alloc>::pointer may have internal state, but we assume that derefencing it points to some external memory.
			static consteval bool c_bHasStashingIndex() noexcept { return false; }

			using size_type=typename std::allocator_traits<Alloc>::size_type;
			using difference_type=typename std::allocator_traits<Alloc>::difference_type;
			using value_type=T;

			constexpr simple_deque() noexcept
				: m_ptBeginBlock()
				, m_ptEndBlock()
				, m_ptBegin()
				, m_ptEnd()
			{
				AssertInvariant();
			}

			simple_deque(simple_deque const& rhs) MAYTHROW {
				internal_copy(rhs); // MAYTHROW
				AssertInvariant();
			}
				
			simple_deque(simple_deque&& rhs) noexcept
				: m_ptBeginBlock(rhs.m_ptBeginBlock)
				, m_ptEndBlock(rhs.m_ptEndBlock)
				, m_ptBegin(rhs.m_ptBegin)
				, m_ptEnd(rhs.m_ptEnd)
			{
				tc::renew_value(rhs.m_ptBeginBlock);
				tc::renew_value(rhs.m_ptEndBlock);
				tc::renew_value(rhs.m_ptBegin);
				tc::renew_value(rhs.m_ptEnd);
				rhs.AssertInvariant();
				AssertInvariant();
			}

			simple_deque& operator=(simple_deque const& rhs) & MAYTHROW {
				// safe against self-assignment
				if(this==std::addressof(rhs)) {
					_ASSERTNOTIFYFALSE; // self-assignment ever happens?
				} else {
					tc_scope_exit{ AssertInvariant(); };
					auto ptBeginBlock=tc_move(m_ptBeginBlock);
					auto ptEndBlock=tc_move(m_ptEndBlock);
					auto ptBegin=tc_move(m_ptBegin);
					auto ptEnd=tc_move(m_ptEnd);

					try {
						internal_copy(rhs); // MAYTHROW
					} catch(...) {
						m_ptBeginBlock=tc_move(ptBeginBlock);
						m_ptEndBlock=tc_move(ptEndBlock);
						m_ptBegin=tc_move(ptBegin);
						m_ptEnd=tc_move(ptEnd);
						throw;
					}

					if( ptEnd<ptBegin ) {
						do {
							// Inside element dtors, the element is already removed from the container.
							// Inside element dtors, other, not yet destroyed elements may also be no longer
							// in the container, _or the container may be empty_.
							std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*ptBegin));
							++ptBegin;
						} while(ptBegin!=ptEndBlock);
						ptBegin=ptBeginBlock;
					}
					while(ptBegin!=ptEnd) {
						// Inside element dtors, the element is already removed from the container.
						// Inside element dtors, other, not yet destroyed elements may also be no longer
						// in the container, _or the container may be empty_.
						std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*ptBegin));
						++ptBegin;
					};
					std::allocator_traits<Alloc>::deallocate(m_alloc, ptBeginBlock,ptEndBlock-ptBeginBlock);
				}
				return *this;
			}

			TC_ASSIGN_BY_RENEW(simple_deque, simple_deque&&)

			~simple_deque() {
				if(m_ptBeginBlock) {
					clear();
					std::allocator_traits<Alloc>::deallocate(m_alloc, m_ptBeginBlock,m_ptEndBlock-m_ptBeginBlock);
				}
			}

		private:
			TC_STATIC_FINAL(begin_index)() const& noexcept -> tc_index {
				return m_ptBegin;
			}

			TC_STATIC_FINAL(end_index)() const& noexcept -> tc_index {
				return m_ptEnd;
			}	

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) noexcept -> decltype(auto) {
				return tc::forward_like<decltype(self)>(*idx);
			}

			TC_STATIC_FINAL(increment_index)(tc_index& idx) const& noexcept ->void {
				_ASSERT(idx!=m_ptEnd);
				++idx;
				if(idx==m_ptEndBlock) {
					idx=m_ptBeginBlock;
				}
			}

			TC_STATIC_FINAL(decrement_index)(tc_index& idx) const& noexcept ->void {
				_ASSERT(idx!=m_ptBegin);
				if(idx==m_ptBeginBlock) {
					idx=m_ptEndBlock;
				}
				--idx;
			}

			TC_STATIC_FINAL(advance_index)(tc_index& idx, difference_type d) const& noexcept -> void {
				auto const dToEnd=m_ptEndBlock-idx;
				if(dToEnd<=d) {
					idx=m_ptBeginBlock+(d-dToEnd);
					return;
				}
				auto const dToBegin=m_ptBeginBlock-idx; // negative or 0
				if(d<dToBegin) {
					idx=m_ptEndBlock+(d-dToBegin);
					return;
				}
				idx+=d;
			}

			TC_STATIC_FINAL(distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& noexcept -> difference_type {
				return idxRhs-idxLhs+((idxRhs < m_ptBegin)-(idxLhs < m_ptBegin))*(m_ptEndBlock-m_ptBeginBlock);
			}

			TC_STATIC_FINAL(middle_point)( tc_index & idxBegin, tc_index const& idxEnd ) const& noexcept -> void {
				this->advance_index(idxBegin,this->distance_to_index(idxBegin,idxEnd)/2);
			}

		public:
			void pop_back() & noexcept {
				this->decrement_index(m_ptEnd);
				// Inside element dtors, the element is already removed from the container.
				std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*m_ptEnd));
				AssertInvariant();
			}

			void pop_front() & noexcept {
				auto const ptOldBegin=m_ptBegin;
				this->increment_index(m_ptBegin);
				// Inside element dtors, the element is already removed from the container.
				std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*ptOldBegin));
				AssertInvariant();
			}

			template<typename It>
			void take_inplace( It&& it ) & noexcept {
				while( it.get_index()!=m_ptEnd ) {
					pop_back();
				}
			}

			template<typename It>
			void drop_inplace( It&& it ) & noexcept {
				while( it.get_index()!=m_ptBegin ) {
					pop_front();
				}
			}

			void clear() & noexcept {
				while(!tc::empty(*this)) {
					pop_back();
				}
			}

			template<typename... Args>
			T& emplace_back( Args&&... args ) & MAYTHROW {
				tc_scope_exit {
					_ASSERT(m_ptBegin != m_ptEnd);
					AssertInvariant();
				};
				// m_ptEnd and m_ptEndBlock may be nullptr. Incrementing nullptr is UB. But nullptr-nullptr is ok and =0:
				//	http://stackoverflow.com/questions/27681633/subtraction-of-two-nullptr-values-guaranteed-to-be-zero
				// UB if distance is larger than tc::all_values_interval<difference_type>[tc::hi]
				tc_index ptNewEnd=m_ptEndBlock-m_ptEnd<2
					? m_ptBeginBlock
					: tc::next(m_ptEnd);
				tc_index ptBack;
				if( ptNewEnd==m_ptBegin ) {
					tc::cont_reserve(*this, capacity()+1); // MAYTHROW
					ptBack=m_ptEnd;
					++m_ptEnd;
				} else {
					ptBack=m_ptEnd;
					m_ptEnd=ptNewEnd;
				}
				try {
					// Inside element ctors, the element is already in the container.
					std::allocator_traits<Alloc>::construct(m_alloc, std::addressof(*ptBack),tc_move_if_owned(args)...); // MAYTHROW
					return *ptBack;
				} catch(...) {
					this->decrement_index(m_ptEnd);
					throw;
				}
			}

			template<typename... Args>
			T& emplace_front( Args&&... args ) & MAYTHROW {
				tc_scope_exit {
					_ASSERT(m_ptBegin != m_ptEnd);
					AssertInvariant();
				};
				tc_index ptNewBegin;
				if(m_ptBegin==m_ptBeginBlock) {
					// m_ptEndBlock may be nullptr. Decrementing nullptr is UB.
					if(!m_ptBeginBlock) goto reallocate;
					ptNewBegin=tc::prev(m_ptEndBlock);
				} else {
					ptNewBegin=tc::prev(m_ptBegin);
				}
				if( ptNewBegin==m_ptEnd ) {
				reallocate:
					tc::cont_reserve(*this, capacity()+1); // MAYTHROW
					m_ptBegin=m_ptEndBlock-1;
				} else {
					m_ptBegin=tc_move(ptNewBegin);
				}
				try {
					// Inside element ctors, the element is already in the container.
					std::allocator_traits<Alloc>::construct(m_alloc, std::addressof(*m_ptBegin),tc_move_if_owned(args)...); // MAYTHROW
					return *m_ptBegin;
				} catch(...) {
					this->increment_index(m_ptBegin);
					throw;
				}
			}

			static constexpr size_type max_size() noexcept {
				// Ensures (byte*)m_ptEndBlock - (byte*)m_ptBeginBlock fits into difference_type.
				return tc::as_unsigned(tc::all_values_interval<difference_type>[tc::hi]) / sizeof(T) - 1;
			}

			size_type capacity() const& noexcept {
				return m_ptBeginBlock == m_ptEndBlock ? 0 : m_ptEndBlock - m_ptBeginBlock - 1;
			}

			void reserve(size_type const nRequestedCapacity) & noexcept {
				_ASSERT(capacity() < nRequestedCapacity); // Use tc::cont_reserve instead of member .reserve

				auto ptBeginBlock=tc_move(m_ptBeginBlock);
				auto ptEndBlock=tc_move(m_ptEndBlock);
				auto ptBegin=tc_move(m_ptBegin);
				auto ptEnd=tc_move(m_ptEnd);

				tc_auto_cref(nNewBlockSize, nRequestedCapacity + 1);
				m_ptBeginBlock=std::allocator_traits<Alloc>::allocate(m_alloc, nNewBlockSize); // MAYTHROW
				m_ptEndBlock=m_ptBeginBlock+nNewBlockSize;
				m_ptBegin=m_ptBeginBlock;
				m_ptEnd=m_ptBeginBlock;
				if(ptBeginBlock) {
					if( ptEnd<ptBegin ) {
						do {
							auto const ptBack=m_ptEnd;
							++m_ptEnd;
							// Inside element ctors, the element is already in the container.
							NOEXCEPT( std::allocator_traits<Alloc>::construct(m_alloc, std::addressof(*ptBack), tc_move_always(*ptBegin)) );
							// Inside element dtors, the element is already removed from the container.
							// Inside element dtors, other, not yet destroyed elements may also be no longer
							// in the container.
							std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*ptBegin));
							++ptBegin;
						} while(ptBegin!=ptEndBlock);
						ptBegin=ptBeginBlock;
					}
					while(ptBegin!=ptEnd) {
						auto const ptBack=m_ptEnd;
						++m_ptEnd;
						// Inside element ctors, the element is already in the container.
						NOEXCEPT( std::allocator_traits<Alloc>::construct(m_alloc, std::addressof(*ptBack), tc_move_always(*ptBegin)) );
						// Inside element dtors, the element is already removed from the container.
						// Inside element dtors, other, not yet destroyed elements may also be no longer
						// in the container.
						std::allocator_traits<Alloc>::destroy(m_alloc, std::addressof(*ptBegin));
						++ptBegin;
					};
					std::allocator_traits<Alloc>::deallocate(m_alloc, ptBeginBlock,ptEndBlock-ptBeginBlock);
				}
				AssertInvariant();
			}

			template<tc::range_of<T> Rng> requires (!tc::prefers_for_each<Rng> && tc::has_size<Rng>)
			friend void append_impl(simple_deque& self, Rng&& rng, tc::constant<true> /*bReserved*/) noexcept(tc::nothrow_range_of<Rng, T>) {
				_ASSERT(tc::size(self) + tc::size(rng) <= self.capacity());
				tc_scope_exit { self.AssertInvariant(); };
				auto it = tc::begin(rng);
				auto itEnd = tc::end(rng);
				if(self.m_ptBegin <= self.m_ptEnd) {
					auto result = tc::ranges::uninitialized_copy(tc_move(it), itEnd, tc_move_always(self.m_ptEnd), self.m_ptEndBlock); // use tc::ranges::uninitialized_copy to workaround gcc bug. MAYTHROW
					if(result.out != self.m_ptEndBlock) {
						_ASSERTEQUAL(result.in, itEnd);
						self.m_ptEnd = tc_move(result).out;
						return;
					}
					it = tc_move(result).in;
					self.m_ptEnd = self.m_ptBeginBlock;
				}
				self.m_ptEnd = std::uninitialized_copy(tc_move(it), tc_move(itEnd), tc_move_always(self.m_ptEnd)); // MAYTHROW
			}

		private:
			constexpr void AssertInvariant() const& noexcept {
				_ASSERT(m_ptBeginBlock == m_ptEndBlock || m_ptEnd < m_ptEndBlock);
			}

			template<typename Rhs>
			void internal_copy(Rhs&& rhs) & MAYTHROW {
				size_type const nCapacity=tc::size(rhs)+1;
				m_ptBeginBlock=std::allocator_traits<Alloc>::allocate(m_alloc, nCapacity); // MAYTHROW
				m_ptEndBlock=m_ptBeginBlock+nCapacity;
				m_ptBegin=m_ptBeginBlock;
				m_ptEnd=m_ptBeginBlock;
				try {
					tc::for_each(tc_move_if_owned(rhs), [&](auto&& s) MAYTHROW { // MAYTHROW
						try {
							auto const ptBack=m_ptEnd;
							++m_ptEnd;
							// Inside element ctors, the element is already in the container.
							std::allocator_traits<Alloc>::construct(m_alloc, std::addressof(*ptBack), tc_move_if_owned(s)); // MAYTHROW
						} catch(...) {
							--m_ptEnd;
							throw;
						}
					});
				} catch(...) {
					clear();
					std::allocator_traits<Alloc>::deallocate(m_alloc, m_ptBeginBlock, nCapacity);
					throw;
				}
			}

			Alloc m_alloc;
			tc_index m_ptBeginBlock;
			tc_index m_ptEndBlock;
			tc_index m_ptBegin;
			tc_index m_ptEnd;
		};
	}
	using simple_deque_adl::simple_deque;
}
