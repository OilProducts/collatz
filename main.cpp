#include <algorithm>
#include <atomic>
#include <cctype>
#include <cstdint>
#include <cmath>
#include <condition_variable>
#include <exception>
#include <iostream>
#include <limits>
#include <map>
#include <mutex>
#include <optional>
#include <queue>
#include <stdexcept>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

namespace {

#if defined(__SIZEOF_INT128__)
using uint128_t = __uint128_t;
#else
#error "Compiler support for 128-bit unsigned integers is required."
#endif

class BigInt {
public:
    BigInt() = default;

    explicit BigInt(std::uint64_t value) {
        if (value == 0) {
            return;
        }
        digits_.push_back(value);
    }

    static BigInt from_decimal(std::string_view text) {
        BigInt result;
        for (char ch : text) {
            if (!std::isdigit(static_cast<unsigned char>(ch))) {
                throw std::invalid_argument("Start value must contain only digits (0-9).");
            }

            result.multiply_small(10);
            result.add_small(static_cast<std::uint64_t>(ch - '0'));
        }

        return result;
    }

    bool is_zero() const {
        return digits_.empty();
    }

    bool is_even() const {
        return digits_.empty() || ((digits_.front() & 1ULL) == 0ULL);
    }

    bool fits_u64() const {
        return digits_.size() <= 1;
    }

    std::uint64_t to_u64() const {
        return digits_.empty() ? 0 : digits_.front();
    }

    void add_small(std::uint64_t value) {
        uint128_t carry = value;
        std::size_t index = 0;

        while (carry != 0) {
            if (index == digits_.size()) {
                digits_.push_back(0);
            }

            uint128_t sum = static_cast<uint128_t>(digits_[index]) + carry;
            digits_[index] = static_cast<std::uint64_t>(sum);
            carry = sum >> 64;
            ++index;
        }
    }

    void multiply_small(std::uint64_t value) {
        if (value == 0 || is_zero()) {
            digits_.clear();
            return;
        }

        std::uint64_t carry = 0;
        for (std::uint64_t& digit : digits_) {
            uint128_t product = static_cast<uint128_t>(digit) * value + carry;
            digit = static_cast<std::uint64_t>(product);
            carry = static_cast<std::uint64_t>(product >> 64);
        }

        if (carry != 0) {
            digits_.push_back(carry);
        }
    }

    void divide_small(std::uint64_t value) {
        (void)divide_small_with_remainder(value);
    }

    void divide_by_two() {
        if (digits_.empty()) {
            return;
        }

        std::uint64_t carry = 0;
        for (std::size_t i = digits_.size(); i-- > 0;) {
            uint128_t current = (static_cast<uint128_t>(carry) << 64) | digits_[i];
            digits_[i] = static_cast<std::uint64_t>(current >> 1);
            carry = static_cast<std::uint64_t>(current & 1ULL);
        }

        normalize();
    }

    void multiply_small_add_small(std::uint64_t multiplier, std::uint64_t addend) {
        if (multiplier == 0) {
            digits_.clear();
            if (addend != 0) {
                digits_.push_back(addend);
            }
            return;
        }

        if (digits_.empty()) {
            if (addend != 0) {
                digits_.push_back(addend);
            }
            return;
        }

        std::uint64_t carry = addend;
        for (std::uint64_t& digit : digits_) {
            uint128_t product = static_cast<uint128_t>(digit) * multiplier + carry;
            digit = static_cast<std::uint64_t>(product);
            carry = static_cast<std::uint64_t>(product >> 64);
        }

        if (carry != 0) {
            digits_.push_back(carry);
        }
    }

    void add_big(const BigInt& other) {
        const std::size_t max_size = std::max(digits_.size(), other.digits_.size());
        digits_.resize(max_size, 0);

        uint128_t carry = 0;
        for (std::size_t i = 0; i < max_size; ++i) {
            uint128_t lhs = digits_[i];
            uint128_t rhs = (i < other.digits_.size()) ? other.digits_[i] : 0;
            uint128_t sum = lhs + rhs + carry;
            digits_[i] = static_cast<std::uint64_t>(sum);
            carry = sum >> 64;
        }

        if (carry != 0) {
            digits_.push_back(static_cast<std::uint64_t>(carry));
        }
    }

    void increment() {
        add_small(1);
    }

    friend bool operator==(const BigInt& lhs, const BigInt& rhs) {
        return lhs.digits_ == rhs.digits_;
    }

    friend bool operator!=(const BigInt& lhs, const BigInt& rhs) {
        return !(lhs == rhs);
    }

    friend bool operator<(const BigInt& lhs, const BigInt& rhs) {
        if (lhs.digits_.size() != rhs.digits_.size()) {
            return lhs.digits_.size() < rhs.digits_.size();
        }

        for (std::size_t i = lhs.digits_.size(); i-- > 0;) {
            if (lhs.digits_[i] != rhs.digits_[i]) {
                return lhs.digits_[i] < rhs.digits_[i];
            }
        }

        return false;
    }

    friend bool operator>(const BigInt& lhs, const BigInt& rhs) {
        return rhs < lhs;
    }

    friend bool operator<=(const BigInt& lhs, const BigInt& rhs) {
        return !(rhs < lhs);
    }

    friend bool operator>=(const BigInt& lhs, const BigInt& rhs) {
        return !(lhs < rhs);
    }

    friend std::ostream& operator<<(std::ostream& os, const BigInt& value) {
        if (value.is_zero()) {
            os << '0';
            return os;
        }

        BigInt temp = value;
        std::string digits;
        digits.reserve(temp.digits_.size() * 20);

        while (!temp.is_zero()) {
            std::uint64_t remainder = temp.divide_small_with_remainder(10);
            digits.push_back(static_cast<char>('0' + remainder));
        }

        std::reverse(digits.begin(), digits.end());
        os << digits;
        return os;
    }

private:
    std::vector<std::uint64_t> digits_;

    void normalize() {
        while (!digits_.empty() && digits_.back() == 0) {
            digits_.pop_back();
        }
    }

    std::uint64_t divide_small_with_remainder(std::uint64_t value) {
        if (value == 0) {
            throw std::invalid_argument("Division by zero.");
        }

        std::uint64_t remainder = 0;
        for (std::size_t i = digits_.size(); i-- > 0;) {
            uint128_t current = (static_cast<uint128_t>(remainder) << 64) | digits_[i];
            digits_[i] = static_cast<std::uint64_t>(current / value);
            remainder = static_cast<std::uint64_t>(current % value);
        }

        normalize();
        return remainder;
    }
};

BigInt parse_positive_bigint(std::string_view text) {
    if (text.empty()) {
        throw std::invalid_argument("Value must contain at least one digit.");
    }

    BigInt value = BigInt::from_decimal(text);
    if (value.is_zero()) {
        throw std::invalid_argument("Value must be greater than zero.");
    }

    return value;
}

std::size_t parse_positive_size(std::string_view text) {
    if (text.empty()) {
        throw std::invalid_argument("Count must contain at least one digit.");
    }

    std::size_t parsed = 0;
    for (char ch : text) {
        if (!std::isdigit(static_cast<unsigned char>(ch))) {
            throw std::invalid_argument("Count must contain only digits (0-9).");
        }

        if (parsed > (std::numeric_limits<std::size_t>::max() / 10)) {
            throw std::out_of_range("Count is too large.");
        }

        parsed *= 10;
        const std::size_t digit = static_cast<std::size_t>(ch - '0');
        if (parsed > (std::numeric_limits<std::size_t>::max() - digit)) {
            throw std::out_of_range("Count is too large.");
        }
        parsed += digit;
    }

    if (parsed == 0) {
        throw std::invalid_argument("Count must be greater than zero.");
    }

    return parsed;
}

std::uint64_t parse_positive_u64(std::string_view text) {
    if (text.empty()) {
        throw std::invalid_argument("Start hint must contain at least one digit.");
    }

    std::uint64_t parsed = 0;
    for (char ch : text) {
        if (!std::isdigit(static_cast<unsigned char>(ch))) {
            throw std::invalid_argument("Start hint must contain only digits (0-9).");
        }

        if (parsed > (std::numeric_limits<std::uint64_t>::max() / 10)) {
            throw std::out_of_range("Start hint is too large.");
        }

        parsed *= 10;
        const std::uint64_t digit = static_cast<std::uint64_t>(ch - '0');
        if (parsed > (std::numeric_limits<std::uint64_t>::max() - digit)) {
            throw std::out_of_range("Start hint is too large.");
        }
        parsed += digit;
    }

    if (parsed == 0) {
        throw std::invalid_argument("Start hint must be greater than zero.");
    }

    return parsed;
}

std::uint64_t collatz_length(BigInt value) {
    const BigInt terminating_value{1};
    std::uint64_t steps = 0;

    const auto bump_steps = [&]() {
        if (steps == std::numeric_limits<std::uint64_t>::max()) {
            throw std::overflow_error("Collatz length exceeded 64-bit counter capacity.");
        }
        ++steps;
    };

    if (value.fits_u64()) {
        std::uint64_t current = value.to_u64();
        const std::uint64_t odd_threshold = (std::numeric_limits<std::uint64_t>::max() - 1ULL) / 3ULL;

        while (true) {
            if (current == 1) {
                return steps;
            }

            if ((current & 1ULL) == 0ULL) {
                current >>= 1;
                bump_steps();
                continue;
            }

            if (current <= odd_threshold) {
                current = current * 3ULL + 1ULL;
                bump_steps();
                continue;
            }

            value = BigInt(current);
            value.multiply_small_add_small(3, 1);
            bump_steps();
            break;
        }
    }

    while (value != terminating_value) {
        if (value.is_even()) {
            value.divide_by_two();
        } else {
            value.multiply_small_add_small(3, 1);
        }

        bump_steps();
    }

    return steps;
}

class RecordTracker {
public:
    void consider(const BigInt& start, std::uint64_t steps) {
        if (steps <= best_) {
            return;
        }

        best_ = steps;
        std::cout << start << ": " << steps << '\n';
    }

private:
    std::uint64_t best_ = 0;
};

class BasePrimeTable {
public:
    BasePrimeTable() : limit_(1) {}

private:
    std::vector<std::uint64_t> primes_;
    std::uint64_t limit_;

    void initialize_if_needed() {
        if (limit_ >= 2) {
            return;
        }
        primes_.push_back(2);
        limit_ = 2;
    }

public:
    const std::vector<std::uint64_t>& ensure(std::uint64_t limit) {
        if (limit <= limit_) {
            return primes_;
        }

        initialize_if_needed();

        std::uint64_t candidate = std::max<std::uint64_t>(limit_ + 1, 3);
        if ((candidate & 1ULL) == 0ULL) {
            ++candidate;
        }

        for (; candidate <= limit; candidate += 2) {
            bool is_prime = true;
            for (std::uint64_t prime : primes_) {
                if (prime > candidate / prime) {
                    break;
                }
                if (candidate % prime == 0) {
                    is_prime = false;
                    break;
                }
            }
            if (is_prime) {
                primes_.push_back(candidate);
            }
        }

        limit_ = limit;
        return primes_;
    }
};

template <typename T>
class BlockingQueue {
public:
    void push(T value) {
        std::lock_guard<std::mutex> lock(mutex_);
        if (closed_) {
            throw std::runtime_error("Attempted to push onto a closed queue.");
        }
        queue_.push(std::move(value));
        cv_.notify_one();
    }

    std::optional<T> pop() {
        std::unique_lock<std::mutex> lock(mutex_);
        cv_.wait(lock, [this]() { return closed_ || !queue_.empty(); });
        if (queue_.empty()) {
            return std::nullopt;
        }
        T value = std::move(queue_.front());
        queue_.pop();
        return value;
    }

    void close() {
        std::lock_guard<std::mutex> lock(mutex_);
        closed_ = true;
        cv_.notify_all();
    }

private:
    std::mutex mutex_;
    std::condition_variable cv_;
    std::queue<T> queue_;
    bool closed_ = false;
};

struct Task {
    std::size_t index = 0;
    bool is_sequence = false;
    BigInt sequence_start;
    std::size_t sequence_count = 0;
    std::vector<BigInt> direct_starts;
};

struct Result {
    std::size_t index = 0;
    std::vector<std::pair<BigInt, std::uint64_t>> values;
};

void worker_loop(BlockingQueue<Task>& tasks,
                 BlockingQueue<Result>& results,
                 std::atomic<std::size_t>& active_workers) {
    while (auto task_opt = tasks.pop()) {
        Task task = std::move(*task_opt);
        std::vector<std::pair<BigInt, std::uint64_t>> computed;
        computed.reserve(4);
        std::uint64_t chunk_best = 0;

        auto evaluate_start = [&](BigInt start_value) {
            std::uint64_t steps = collatz_length(start_value);
            if (steps > chunk_best) {
                chunk_best = steps;
                computed.emplace_back(std::move(start_value), steps);
            }
        };

        if (task.is_sequence) {
            BigInt current = task.sequence_start;
            for (std::size_t i = 0; i < task.sequence_count; ++i) {
                evaluate_start(current);
                if (i + 1 < task.sequence_count) {
                    current.increment();
                }
            }
        } else {
            for (BigInt& start_ref : task.direct_starts) {
                evaluate_start(std::move(start_ref));
            }
        }

        results.push(Result{task.index, std::move(computed)});
    }

    if (active_workers.fetch_sub(1, std::memory_order_acq_rel) == 1) {
        results.close();
    }
}

void consume_results(BlockingQueue<Result>& results, RecordTracker& tracker) {
    std::map<std::size_t, Result> pending;
    std::size_t next_index = 0;

    const auto flush_pending = [&]() {
        auto it = pending.find(next_index);
        while (it != pending.end()) {
            for (const auto& entry : it->second.values) {
                tracker.consider(entry.first, entry.second);
            }
            pending.erase(it);
            ++next_index;
            it = pending.find(next_index);
        }
    };

    while (true) {
        auto result_opt = results.pop();
        if (!result_opt.has_value()) {
            break;
        }

        Result result = std::move(*result_opt);
        pending.emplace(result.index, std::move(result));
        flush_pending();
    }

    flush_pending();

    if (!pending.empty()) {
        throw std::runtime_error("Results queue closed with pending entries.");
    }
}

template <typename Generator>
void process_sequence(Generator generator, RecordTracker& tracker) {
    BlockingQueue<Task> tasks;
    BlockingQueue<Result> results;

    const unsigned int concurrency_hint = std::thread::hardware_concurrency();
    const std::size_t worker_count = static_cast<std::size_t>(concurrency_hint == 0 ? 1 : concurrency_hint);

    std::atomic<std::size_t> active_workers(worker_count);
    std::vector<std::jthread> workers;
    workers.reserve(worker_count);

    for (std::size_t i = 0; i < worker_count; ++i) {
        workers.emplace_back([&](std::stop_token) { worker_loop(tasks, results, active_workers); });
    }

    std::jthread collector([&] { consume_results(results, tracker); });

    std::size_t index = 0;

    generator([&](Task task) {
        task.index = index++;
        tasks.push(std::move(task));
    });

    tasks.close();
    workers.clear();
    collector.join();
}

void run_single(std::string_view value_text, RecordTracker& tracker) {
    const BigInt value = parse_positive_bigint(value_text);

    process_sequence(
        [&](auto&& emit) {
            Task task;
            task.is_sequence = true;
            task.sequence_start = value;
            task.sequence_count = 1;
            emit(std::move(task));
        },
        tracker);
}

void run_range(std::string_view start_text, std::string_view end_text, RecordTracker& tracker) {
    BigInt start = parse_positive_bigint(start_text);
    BigInt end = parse_positive_bigint(end_text);

    if (end < start) {
        throw std::invalid_argument("Range end must be greater than or equal to range start.");
    }

    process_sequence(
        [&](auto&& emit) {
            constexpr std::size_t chunk_size = 1u << 20;
            BigInt current = start;

            while (current <= end) {
                Task task;
                task.is_sequence = true;
                task.sequence_start = current;

                BigInt limit = current;
                limit.add_small(chunk_size);
                if (limit <= end) {
                    task.sequence_count = chunk_size;
                    emit(std::move(task));
                    current = std::move(limit);
                    continue;
                }

                std::size_t count = 0;
                BigInt next = current;
                while (count < chunk_size && next <= end) {
                    ++count;
                    next.increment();
                }

                task.sequence_count = count;
                emit(std::move(task));

                if (next > end) {
                    break;
                }

                current = std::move(next);
            }
        },
        tracker);
}

void run_primes(std::string_view count_text, std::optional<std::string_view> start_hint, RecordTracker& tracker) {
    const std::size_t count = parse_positive_size(count_text);
    std::uint64_t candidate = 2;

    if (start_hint.has_value()) {
        candidate = parse_positive_u64(*start_hint);
        if (candidate < 2) {
            candidate = 2;
        }
    }

    process_sequence(
        [&](auto&& emit) {
            constexpr std::size_t chunk_size = 1024;
            constexpr std::uint64_t segment_span = 1ULL << 20;  // numbers per sieve segment

            BasePrimeTable base_primes;

            std::size_t generated = 0;
            std::uint64_t next_candidate = candidate;

            std::vector<BigInt> chunk;
            chunk.reserve(chunk_size);

            auto flush_chunk = [&]() {
                if (chunk.empty()) {
                    return;
                }
                Task task;
                task.is_sequence = false;
                task.direct_starts = std::move(chunk);
                emit(std::move(task));
                chunk.clear();
                chunk.reserve(chunk_size);
            };

            auto push_prime = [&](std::uint64_t value) {
                chunk.emplace_back(value);
                ++generated;
                if (chunk.size() == chunk_size) {
                    flush_chunk();
                }
            };

            if (next_candidate <= 2) {
                push_prime(2);
                if (generated == count) {
                    flush_chunk();
                    return;
                }
                next_candidate = 3;
            }

            if ((next_candidate & 1ULL) == 0ULL) {
                if (next_candidate == std::numeric_limits<std::uint64_t>::max()) {
                    throw std::out_of_range("Prime search exceeded 64-bit limit.");
                }
                ++next_candidate;
            }

            while (generated < count) {
                std::uint64_t segment_low = std::max<std::uint64_t>(next_candidate, 3);
                if ((segment_low & 1ULL) == 0ULL) {
                    segment_low += 1;
                }

                std::uint64_t segment_high;
                if (segment_low > std::numeric_limits<std::uint64_t>::max() - segment_span) {
                    segment_high = std::numeric_limits<std::uint64_t>::max();
                } else {
                    segment_high = segment_low + segment_span;
                }
                if (segment_high <= segment_low) {
                    segment_high = std::numeric_limits<std::uint64_t>::max();
                }

                const std::uint64_t base_limit =
                    static_cast<std::uint64_t>(std::sqrt(static_cast<long double>(segment_high))) + 1;
                const std::vector<std::uint64_t>& primes = base_primes.ensure(base_limit);

                const std::uint64_t segment_length_u64 = segment_high - segment_low;
                if (segment_length_u64 == 0) {
                    break;
                }
                if (segment_length_u64 > static_cast<std::uint64_t>(std::numeric_limits<std::size_t>::max())) {
                    throw std::overflow_error("Segment size exceeds addressable memory.");
                }
                std::vector<bool> sieve(static_cast<std::size_t>(segment_length_u64), true);

                for (std::uint64_t prime : primes) {
                    std::uint64_t start;
                    if (prime > std::numeric_limits<std::uint64_t>::max() / prime) {
                        start = segment_low;
                    } else {
                        start = prime * prime;
                    }
                    if (start < segment_low) {
                        const std::uint64_t remainder = segment_low % prime;
                        start = remainder == 0 ? segment_low : (segment_low + (prime - remainder));
                    }
                    if (start >= segment_high) {
                        continue;
                    }
                    for (std::uint64_t composite = start; composite < segment_high; composite += prime) {
                        sieve[static_cast<std::size_t>(composite - segment_low)] = false;
                    }
                }

                for (std::uint64_t value = segment_low; value < segment_high && generated < count; ++value) {
                    if ((value & 1ULL) == 0ULL) {
                        continue;
                    }
                    if (value < next_candidate) {
                        continue;
                    }
                    if (!sieve[static_cast<std::size_t>(value - segment_low)]) {
                        continue;
                    }
                    push_prime(value);
                }

                if (segment_high == std::numeric_limits<std::uint64_t>::max()) {
                    break;
                }

                next_candidate = segment_high;
                if ((next_candidate & 1ULL) == 0ULL) {
                    if (next_candidate == std::numeric_limits<std::uint64_t>::max()) {
                        throw std::out_of_range("Prime search exceeded 64-bit limit.");
                    }
                    ++next_candidate;
                }
            }

            flush_chunk();
        },
        tracker);
}

void print_usage(const char* program_name) {
    std::cerr << "Usage:\n"
              << "  " << program_name << " single <positive-integer>\n"
              << "  " << program_name << " range <start> <end>\n"
              << "  " << program_name << " primes <count> [start-hint]\n";
}

}  // namespace

int main(int argc, char* argv[]) {
    if (argc < 3) {
        print_usage(argv[0]);
        return 1;
    }

    const std::string_view mode{argv[1]};
    RecordTracker tracker;

    try {
        if (mode == "single") {
            if (argc != 3) {
                print_usage(argv[0]);
                return 1;
            }
            run_single(argv[2], tracker);
        } else if (mode == "range") {
            if (argc != 4) {
                print_usage(argv[0]);
                return 1;
            }
            run_range(argv[2], argv[3], tracker);
        } else if (mode == "primes") {
            if (argc != 3 && argc != 4) {
                print_usage(argv[0]);
                return 1;
            }
            if (argc == 4) {
                run_primes(argv[2], std::string_view{argv[3]}, tracker);
            } else {
                run_primes(argv[2], std::nullopt, tracker);
            }
        } else {
            print_usage(argv[0]);
            return 1;
        }
    } catch (const std::exception& ex) {
        std::cerr << "Error: " << ex.what() << '\n';
        return 1;
    }

    return 0;
}
