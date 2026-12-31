#define STRICT_R_HEADERS
#include <Rcpp.h>
#include <iostream>
#include <fstream>
#include <string>
#include <sstream>
#include <cfloat>
#include <cstdint>
#include <cstring>
#include <map>
#include <vector>

using namespace Rcpp;
using namespace std;

namespace patch {
template < typename T > std::string to_string( const T& n ) {
  std::ostringstream stm ;
  stm << n ;
  return stm.str() ;
}
}

// tuomo.a.nieminen@gmail.com
// 2018

// C++ code to parse log records from .gt3x files
// Implementation is based on documentation here: https://github.com/actigraph/GT3X-File-Format


// ----------
// Constants
// ----------

const int N_ACTIVITYCOLUMNS = 3; // accelometer measures in three directions: x,y,z
const int TIME_UNIT = 100; // hundreth of a second


// The gt3x logrecord types.
enum LogRecordType {
  RECORDTYPE_ACTIVITY         = 0x00, // One second of raw activity samples packed into 12-bit values in YXZ order.
  RECORDTYPE_BATTERY          = 0x02, // Battery voltage in millivolts as a little-endian unsigned short (2 bytes).
  RECORDTYPE_EVENT            = 0x03, // Logging records used for internal debugging.
  RECORDTYPE_VHEART_RATE_BPM  = 0x04, // Heart rate average beats per minute (BPM) as one byte unsigned integer.
  RECORDTYPE_LUX              = 0x05, // Lux value as a little-endian unsigned short (2 bytes).
  RECORDTYPE_METADATA         = 0x06, // Arbitrary metadata content. The first record in every log is contains subject data in JSON format.
  RECORDTYPE_TAG              = 0x07, // 13 Byte Serial, 1 Byte Tx Power, 1 Byte (signed) RSSI
  RECORDTYPE_EPOCH            = 0x09, // EPOCH	60-second epoch data
  RECORDTYPE_HEART_RATE_ANT   = 0x0B, // Heart Rate RR information from ANT+ sensor.
  RECORDTYPE_EPOCH2           = 0x0C, // 60-second epoch data
  RECORDTYPE_CAPSENSE         = 0x0D, // Capacitive sense data
  RECORDTYPE_HEART_RATE_BLE   = 0x0E, // Bluetooth heart rate information (BPM and RR). This is a Bluetooth standard format.
  RECORDTYPE_EPOCH3           = 0x0F, // 60-second epoch data
  RECORDTYPE_EPOCH4           = 0x10, // 60-second epoch data
  RECORDTYPE_PARAMETERS       = 0x15, // Records various configuration parameters and device attributes on initialization.
  RECORDTYPE_SENSOR_SCHEMA    = 0x18, // This record allows dynamic definition of a SENSOR_DATA record format.
  RECORDTYPE_SENSOR_DATA      = 0x19, // This record stores sensor data according to a SENSOR_SCHEMA definition.
  RECORDTYPE_ACTIVITY2        = 0x1A  // One second of raw activity samples as little-endian signed-shorts in XYZ order.
};


// these are needed by decodeFloatParameterValue()
// const double PARAM_FLOAT_MINIMUM = 0.00000011920928955078125;  /* 2^-23 */
const double PARAM_FLOAT_MAXIMUM = 8388608.0;                  /* 2^23  */
const uint32_t PARAM_ENCODED_MINIMUM = 0x00800000;
const uint32_t PARAM_ENCODED_MAXIMUM = 0x007FFFFF;
const uint32_t PARAM_SIGNIFICAND_MASK = 0x00FFFFFFu;
// const int PARAM_EXPONENT_MINIMUM = -128;
// const int PARAM_EXPONENT_MAXIMUM = 127;
const uint32_t PARAM_EXPONENT_MASK = 0xFF000000u;
const int PARAM_EXPONENT_OFFSET = 24;

// -------------
// END Constants


// ---------------------------------------------------------------------------
// Buffered byte source
// ---------------------------------------------------------------------------
//
// The parser used to pull the file apart with one `istream::read()` per 2-byte
// sample channel, one `istream::get()` per 12-bit nibble pair, and a
// `seekg()` per skipped record. Each of those is a virtual call into
// std::filebuf, and seekg() additionally flushes filebuf's get area, so every
// skipped record threw away the read-ahead buffer and forced a fresh syscall.
// Profiling an 8.7M-sample file put ~45% of parse time in filebuf::underflow,
// memmove and seekoff.
//
// ByteStream keeps a large window of the file in memory and hands out a
// pointer into it, so a whole log record is decoded in place with no copying
// and no per-field call. It owns nothing but a std::vector, so there is no new
// dependency.
class ByteStream {
public:
  ByteStream(const char* path, size_t capacity = (size_t)1 << 20)
    : buf_(capacity < 128 ? 128 : capacity), pos_(0), end_(0), eof_(false) {
    stream_.open(path, std::ios_base::binary);
  }

  bool is_open() const { return stream_.is_open(); }

  // Returns a pointer to the next `n` bytes of the file, or NULL once the file
  // is exhausted. `*got` reports how many bytes are really there: it is less
  // than `n` only at end of file, so callers must check it before trusting the
  // full window.
  const unsigned char* window(size_t n, size_t* got) {
    if (avail() < n) fill(n);
    size_t have = avail();
    *got = have < n ? have : n;
    return have > 0 ? buf_.data() + pos_ : NULL;
  }

  // Advance past bytes the caller has finished with. `n` must not exceed the
  // `*got` of the window it came from.
  void consume(size_t n) { pos_ += n; }

  void close() { stream_.close(); }

private:
  size_t avail() const { return end_ - pos_; }

  void fill(size_t need) {
    if (need > buf_.size()) {
      // Only reachable if a caller asks for a window larger than the default
      // capacity; grow rather than silently truncating.
      std::vector<unsigned char> bigger(need * 2);
      std::memcpy(bigger.data(), buf_.data() + pos_, avail());
      end_ -= pos_;
      pos_ = 0;
      buf_.swap(bigger);
    } else if (pos_ > 0) {
      std::memmove(buf_.data(), buf_.data() + pos_, avail());
      end_ -= pos_;
      pos_ = 0;
    }
    while (!eof_ && end_ < need) {
      stream_.read(reinterpret_cast<char*>(buf_.data()) + end_,
                   (std::streamsize)(buf_.size() - end_));
      std::streamsize n = stream_.gcount();
      if (n <= 0) {
        eof_ = true;
        break;
      }
      end_ += (size_t)n;
    }
  }

  std::ifstream stream_;
  std::vector<unsigned char> buf_;
  size_t pos_;
  size_t end_;
  bool eof_;
};

// ---------------------------------------------------------------------------
// END Buffered byte source


// ----------------
// PARSE PARAMETERS
// ----------------


// Helper for ParseParameters() to decode float valued parameters
double decodeFloatParameterValue(const uint32_t value) {
  double significand;
  double exponent;
  int32_t i32;

  /* handle numbers that are too big */
  if (PARAM_ENCODED_MAXIMUM == value)
    return DBL_MAX;
  else if (PARAM_ENCODED_MINIMUM == value)
    return -DBL_MAX;

  /* extract the exponent */
  i32 = (int32_t) ((value & PARAM_EXPONENT_MASK) >> PARAM_EXPONENT_OFFSET);
  if (0 != (i32 & 0x80))
    i32 = (int32_t)((uint32_t)i32 | 0xFFFFFF00u);
  exponent = (double)i32;

  /* extract the significand */
  i32 = (int32_t)(value & PARAM_SIGNIFICAND_MASK);
  if (0 != (i32 & PARAM_ENCODED_MINIMUM))
    i32 = (Int32)((uint32_t)i32 | 0xFF000000u);
  significand = (double)i32 / PARAM_FLOAT_MAXIMUM;

  /* calculate the floating point value */
  return significand * pow(2.0, exponent);
}

// saves the start time from log.bin parameters and prints all of the parameters (if verbose = true)
// ref: https://github.com/actigraph/GT3X-File-Format/blob/master/LogRecords/Parameters.md
// Returns the number of payload bytes consumed, which is the largest multiple
// of 8 that fits in `bytes` -- the same amount the stream-based version read.
size_t ParseParameters(const unsigned char* payload, int bytes, uint32_t& start_time, bool verbose, uint32_t& features) {
  // The record payload is of variable length consisting of 8-byte key/value pairs.
  int n_params = bytes / 8;
  uint16_t address;
  uint16_t key;
  uint32_t value;
  double decoded_value;
  size_t off = 0;

  if(verbose)
    Rcout << "---GT3X PARAMETERS\n";

  for(int i = 0; i < n_params; ++i) {
    std::memcpy(&address, payload + off, 2);
    std::memcpy(&key,     payload + off + 2, 2);
    std::memcpy(&value,   payload + off + 4, 4);
    off += 8;

    if(verbose)
      Rcout << "address: " << address << " key: " << key;

    if(address == 0) {

      // these are floats that must be converted
      if( ( (key == 49) | (key == 51) | (key == 55) | (key == 57) | (key == 58) ) ) {
        decoded_value = decodeFloatParameterValue(value);
        if(verbose)
          Rcout << " value: " << decoded_value << "\n";
        // all_params.push_back(Rcpp::as<std::string>(decoded_value));

      }
      else {
        if(verbose)
          Rcout <<  " value: " << value << "\n";
        // all_params = value;
      }

    }

    else if(address == 1) {
      if(key == 12) { // start time
        start_time = (uint32_t)value;
        if(verbose)
          Rcout << " (start time) ";
        // all_params.push_back("start time");
        // all_params.push_back(Rcpp::as<std::string>(start_time));
      }
      if(key == 2) { // features
        features = (uint32_t)value;
        if(verbose)
          Rcout << " (features) ";
        // all_params.push_back("features");
        // all_params.push_back(Rcpp::as<std::string>(features));
      }
      if(verbose)
        Rcout <<  " value: " << value << "\n";

    }
  }
  if(verbose)
    Rcout << "---END PARAMETERS\n\n";

  return off;
}

// --------------------
// END Parse parameters



// ---------------------------------------------
// Activity parsers for the two possible formats
// ---------------------------------------------


// The number of time units since start_time for the i:th sample of a payload,
// split into the parts that are fixed for a whole record -- the record's
// offset from the recording start, and the spacing between its samples -- and
// the part that varies per sample. This used to be a createTimeStamp() call
// per sample, which recomputed 1.0 / sample_rate every time; hoisting the
// division out evaluates the same expression, in the same order, on the same
// values, so the timestamps are bit-for-bit what it produced.
//
// payload_start and start_time are both uint32_t, so `payload_start -
// start_time` would be evaluated in unsigned arithmetic BEFORE the cast to
// double: a record timestamped before start_time wrapped to roughly 4.29e9
// instead of going negative. Each operand is cast first so the difference is
// a true signed one.
struct TimeBase {
  double offset;
  double step;
  TimeBase(uint32_t payload_start, int sample_rate, uint32_t start_time)
    : offset( (double_t)payload_start - (double_t)start_time ),
      step( 1.0 / sample_rate ) {}
  double at(int i) const { return ( offset + (double_t)i * step ) * TIME_UNIT; }
};

// Scaling and rounding used to be a second pass over the whole matrix in
// scaleAndRoundActivity(), re-reading hundreds of MB that had just been
// written. It is the same expression applied to the same value, so folding it
// into the decode loop is bit-for-bit identical and saves the pass.
static inline double scaleSample(double raw, double scale, double digit_multiplier) {
  return round( (raw / scale) * digit_multiplier ) / digit_multiplier;
}


// Parse second of activity data (type 2) and insert into matrix 'out'
// ref: https://github.com/actigraph/GT3X-File-Format/blob/master/LogRecords/Activity2.md
// Returns payload bytes consumed.
size_t ParseActivity2(const unsigned char* payload, double* activity, double* timeStamps,
                      R_xlen_t nrow, int start, int sample_size,
                      const TimeBase& tb, double scale, double digit_multiplier) {
  double* col0 = activity + start;
  double* col1 = col0 + nrow;
  double* col2 = col1 + nrow;
  size_t off = 0;

  for(int i = 0; i < sample_size; ++i) {
    int16_t v0, v1, v2;
    std::memcpy(&v0, payload + off,     2);
    std::memcpy(&v1, payload + off + 2, 2);
    std::memcpy(&v2, payload + off + 4, 2);
    off += 6;
    col0[i] = scaleSample((double)v0, scale, digit_multiplier);
    col1[i] = scaleSample((double)v1, scale, digit_multiplier);
    col2[i] = scaleSample((double)v2, scale, digit_multiplier);
    timeStamps[start + i] = tb.at(i);
  }
  return off;
}


// Parse a second of activity data (type 1) and insert into matrix 'out'
// ref: https://github.com/actigraph/GT3X-File-Format/blob/master/LogRecords/Activity.md
// Returns payload bytes consumed. `ts_index` is the sample index the first
// decoded sample has within its TimeBase; it is 0 for a gt3x log record, whose
// timestamps restart at the record's own payload time, and the running sample
// count for the NHANES format, which is one continuous run from the start of
// the file.
size_t ParseActivity(const unsigned char* payload, double* activity, double* timeStamps,
                     R_xlen_t nrow, int start, int sample_size,
                     const TimeBase& tb, double scale, double digit_multiplier,
                     int ts_index = 0) {

  bool odd = 0;
  int current = 0;
  size_t off = 0;
  double* col[N_ACTIVITYCOLUMNS];
  for (int j = 0; j < N_ACTIVITYCOLUMNS; ++j)
    col[j] = activity + start + (R_xlen_t)j * nrow;

  for(int i = 0; i < sample_size; ++i) {
    for (int j = 0; j < N_ACTIVITYCOLUMNS; ++j) {
      uint16_t shifter;

      if (!odd) {
        current = payload[off++];

        // (0xFF=1111 1111) shifter = 0000 0000 current[1] 0000
        shifter = (uint16_t)((current & 0xFF) << 4);

        current = payload[off++];

        // (0xF0=1111 0000) shifter = 0000 0000 current[1] current[2]
        shifter |= (uint16_t)((current & 0xF0) >> 4);
      }
      else {

        // (0x0F=0000 1111) shifter = 0000 current[1] 0000 0000
        shifter = (uint16_t)((current & 0x0F) << 8);

        current = payload[off++];

        // (0xFF=1111 1111) shifter = 0000 current [1] 0000 current[2]
        shifter |= (uint16_t)(current & 0xFF);
      }

      // sign-extension
      if (0 != (shifter & 0x0800))
        shifter |= 0xF000;

      // convert to signed int
      col[j][i] = scaleSample((double)(int16_t)shifter, scale, digit_multiplier);
      odd = !odd;
    }
    timeStamps[start + i] = tb.at(ts_index + i);
  }
  return off;
}

// Bytes the 12-bit packing of `sample_size` samples occupies: three channels
// of 12 bits each, i.e. 4.5 bytes per sample, rounded up.
static inline size_t activityBytesNeeded(int sample_size) {
  return ((size_t)sample_size * N_ACTIVITYCOLUMNS * 3 + 1) / 2;
}

// ---------------------------------------------
// END Activity parsers


// Imputation

// Fill a run of samples that the device did not record. The activity values
// are zeroed here rather than relying on the matrix having been allocated
// zero-filled, which lets parseGT3X() skip zeroing the rows it is going to
// overwrite anyway -- on a 100-day allocation that is about a gigabyte of
// memset that no longer happens.
void ImputeZeroes(double* activity, double* timeStamps, R_xlen_t nrow,
                  int total_records, int sample_size, int sample_rate,
                  uint32_t start_time, uint32_t expected_payload_start, bool debug) {

  if(debug)
    Rcout << "imputing " << sample_size << " values at index " << total_records << " \n";

  const TimeBase tb(expected_payload_start, sample_rate, start_time);

  for (int j = 0; j < N_ACTIVITYCOLUMNS; ++j) {
    double* col = activity + total_records + (R_xlen_t)j * nrow;
    for (int i = 0; i < sample_size; ++i)
      col[i] = 0.0;
  }

  for(int i = 0; i < sample_size; ++i)
    timeStamps[i + total_records] = tb.at(i);

}


// -----------------------
// Helpers for gt3x main parser parseGT3X()
// -----------------------

// Insertion-ordered name/value store for the "missingness" attribute.
//
// This was an Rcpp IntegerVector indexed by name. Rcpp resolves a string
// index with a linear scan of the names attribute and grows the vector by
// reallocating it, so a file with many gaps cost O(n^2) string comparisons and
// O(n^2) copying. Collecting here and building the named vector once at the
// end keeps the same semantics -- assigning an existing name overwrites it,
// a new name is appended -- at O(log n) per update.
class MissingnessLog {
public:
  void set(const std::string& key, int value) {
    std::map<std::string, size_t>::iterator it = index_.find(key);
    if (it == index_.end()) {
      index_.insert(std::make_pair(key, values_.size()));
      names_.push_back(key);
      values_.push_back(value);
    } else {
      values_[it->second] = value;
    }
  }

  int64_t total() const {
    int64_t sum = 0;
    for (size_t i = 0; i < values_.size(); ++i)
      sum += (int64_t)values_[i];
    return sum;
  }

  IntegerVector toVector() const {
    IntegerVector out((R_xlen_t)values_.size());
    CharacterVector nm((R_xlen_t)names_.size());
    for (size_t i = 0; i < values_.size(); ++i) {
      out[(R_xlen_t)i] = values_[i];
      nm[(R_xlen_t)i] = names_[i];
    }
    if (values_.size() > 0)
      out.attr("names") = nm;
    return out;
  }

private:
  std::vector<std::string> names_;
  std::vector<int> values_;
  std::map<std::string, size_t> index_;
};


// Convert byte size to sample size for the two possible activity data formats
int bytes2samplesize(uint8_t& type, uint16_t& bytes) {
  int sample_size = 0;
  if(type == RECORDTYPE_ACTIVITY) {
    sample_size = (bytes * 2) / 9;
  }
  else if(type == RECORDTYPE_ACTIVITY2) {
    sample_size = (bytes / 2) / 3;
  }
  return sample_size;
}

// ----------------
// END helpers



//' Parse activity samples from a GT3X file
//'
//' @param filename (char*) path to a log.bin file inside the unzipped gt3x folder, which contains the activity samples
//' @param max_samples Maximum number of rows to parse. The returned matrix will always contain this number of rows, having zeroes if
//' not data is found.
//' @param scale_factor Scale factor for the activity samples.
//' @param sample_rate sampling rate for activity samples.
//' @param start_time starting time of the sample recording.
//' @param batch_begin first second in time relative to start of raw non-imputed recording to include in this batch
//' @param batch_end last second in time relative to start of raw non-imputed recording to include in this batch
//' @param verbose Print the parameters from the log.bin file and other messages?
//' @param impute_zeroes Impute zeros in case there are missingness?
//' @param debug Print information for every activity second
//' @param digits Number of significant digits to round the activity samples to.
//'
//' @return
//' Returns a matrix with max_samples rows and 3 columns with the acceleration samples.
//' The matrix has attributes
//' "time_index", "missingness", "start_time_log", "sample_rate", "impute_zeroes".
//'
// [[Rcpp::export]]
NumericMatrix parseGT3X(const char* filename,
                        const int max_samples,
                        const double scale_factor,
                        const int sample_rate,
                        const uint32_t start_time,
                        const uint32_t batch_begin = 0,
                        const uint32_t batch_end = 0,
                        const bool verbose = false,
                        const bool debug = false,
                        const bool impute_zeroes = false,
                        const int digits = 3) {
  ByteStream reader(filename);

  // Allocated without zero-filling. Every row below total_records is written
  // either by one of the activity parsers or by ImputeZeroes(), and nothing
  // above total_records is ever returned -- the no-impute path slices the
  // matrix down and the impute path runs a final ImputeZeroes() out to
  // max_samples -- so no uninitialised value can reach R. See the parse loop
  // for where each case is covered.
  NumericMatrix activityMatrix(no_init(max_samples, N_ACTIVITYCOLUMNS));
  NumericVector timeStamps(no_init(max_samples));
  double* activity_ptr = REAL(activityMatrix);
  double* timeStamps_ptr = REAL(timeStamps);
  const R_xlen_t nrow = max_samples;
  const double digit_multiplier = pow(10, digits);

  MissingnessLog Missingness;

  const uint8_t RECORD_SEPARATOR = 30;
  const size_t HEADER_BYTES = 7; // 1 type + 4 timestamp + 2 size

  uint8_t type;
  uint8_t item;
  uint16_t size;
  uint32_t payload_start;
  // ParseParameters() assigns these only when the PARAMETERS record carries
  // key 12 (start time) and key 2 (features) at address 1. A file whose
  // PARAMETERS record lacks a key, or that has no PARAMETERS record at all,
  // previously left them indeterminate and read them anyway: undefined
  // behaviour, and for param_start_time a garbage value that went straight
  // into expected_payload_start. Fall back to the header start time, which is
  // what expected_payload_start already defaults to, and to no features.
  uint32_t param_start_time = start_time;
  uint32_t features = 0;
  uint32_t expected_payload_start = start_time;
  int64_t payload_timediff;
  int total_records = 0;
  int sample_size;
  bool have_activity = false;
  bool have_activity2 = false;
  int num_activity = 0;
  int num_activity2 = 0;
  bool use_batching = false;

  // Activity records whose payload timestamp cannot be reconciled with the
  // header start time. Their samples are still returned unchanged; only the
  // time_index entries derived from them are untrustworthy. Reported via the
  // "bad_time_records" attribute so callers can check without the data or its
  // dimensions changing.
  std::vector<int> bad_row_start;
  std::vector<int> bad_n_samples;
  std::vector<double> bad_payload_start;
  std::vector<double> bad_offset_sec;

  // Scratch used only when a record runs past the end of the file, so the
  // decoders always see a full payload instead of reading past the data.
  std::vector<unsigned char> truncated_payload;

  if (debug) {
    Rcout << "Reading Stream...\n";
  }

  uint32_t batch_counter = 0;

  if (batch_end > 0) {
    use_batching = true;
    if (batch_end < batch_begin) {
      Rcout << "batch_begin is higher than batch_end, please check input arguments\n";
    }
  }

  while(true) {

    if (use_batching && batch_counter >= batch_end) {
      break;
    }

    size_t got;
    const unsigned char* p = reader.window(1, &got);
    if (p == NULL || got < 1) {
      break;
    }
    item = *p;
    reader.consume(1);

    if(item == RECORD_SEPARATOR) {
      const unsigned char* head = reader.window(HEADER_BYTES, &got);
      if (head == NULL || got < HEADER_BYTES) {
        // Truncated header: there is no record here to parse.
        break;
      }
      type = head[0];
      std::memcpy(&payload_start, head + 1, 4);
      std::memcpy(&size,          head + 5, 2);
      reader.consume(HEADER_BYTES);

      sample_size = bytes2samplesize(type, size);

      if(sample_size > sample_rate) {
        sample_size = sample_rate;
      }

      // Hand the decoders a complete payload. A record that runs off the end
      // of the file is zero-padded rather than left to read whatever the
      // stream last held, which is what the per-field reads used to do.
      const unsigned char* payload = NULL;
      size_t payload_avail = 0;
      if (size > 0) {
        payload = reader.window(size, &payload_avail);
        if (payload == NULL) {
          break;
        }
        if (payload_avail < size) {
          truncated_payload.assign(size, 0);
          std::memcpy(truncated_payload.data(), payload, payload_avail);
          payload = truncated_payload.data();
        }
      }

      // Number of payload bytes the record's handler actually read. The
      // checksum byte is taken from there, not from payload_start + size:
      // that is where the stream-based parser left the get pointer, and some
      // files rely on it.
      size_t consumed = 0;

      // if (debug)
      // Rcout << "Type: " << LogRecordType(type) << " bytes: " << size << " sampleSize:" << sample_size << "\n";

      // Changing to >= for cases where imputation
      // impute_zeroes when Activity with Sample Size of 0
      // runs into the edge case of them being last index
      if (sample_size + total_records > max_samples) {
        Rcout << "sample_size: " << sample_size << " total_records:" << total_records << "\n";
        Rcout << "sample_size + total_records: " << sample_size + total_records << "\n";
        Rcout << "max_samples: " << max_samples << "\n";
        Rcout << "CPP parser warning: max_samples reached prematurely\n";
        break;
      }

      if(type == RECORDTYPE_PARAMETERS) {
        consumed = ParseParameters(payload, size, param_start_time, verbose, features);
        if (debug) {
          Rcout << "param_start_time: " << param_start_time << "\n";
        }
        expected_payload_start = param_start_time ;
      }

      else if( (type == RECORDTYPE_ACTIVITY) | (type == RECORDTYPE_ACTIVITY2) ) {

        // Both operands are uint32_t, so computing this in unsigned (or
        // casting the unsigned difference to int) turns a payload timestamp
        // that runs BACKWARDS into a large positive difference rather than a
        // negative one: 1564303047 - 4293852926 wraps to 1565417417. Subtract
        // in signed 64-bit so a backwards timestamp stays negative and is
        // recognised as corrupt instead of driving a bogus imputation.
        payload_timediff =
          static_cast<int64_t>(payload_start) -
          static_cast<int64_t>(expected_payload_start);

        if(payload_timediff < 0) {
          if (verbose | debug) {
            Rcout << "!!!CPP parser warning: payload timestamp runs backwards"
                  << ", payload_start:" << payload_start
                  << " expected_payload_start:" << expected_payload_start
                  << " payload_timediff:" << payload_timediff << "\n";
          }
          Rf_warning("!!!CPP parser warning: payload timestamp runs backwards, no imputation");
        }

        if(payload_timediff > 0) {
          // payload_timediff comes straight from the file's payload timestamp,
          // so a corrupt or out-of-order record can make it arbitrarily large.
          // Multiplying in int then inspecting the result for a negative value
          // is both undefined behaviour (signed overflow) and an incomplete
          // test, since a wrapped product can land back on a positive value.
          // Compute in 64-bit and compare against the room actually left in
          // the pre-allocated matrix instead.
          int64_t n_missing64 =
            payload_timediff * static_cast<int64_t>(sample_rate);
          int64_t capacity =
            static_cast<int64_t>(max_samples) - static_cast<int64_t>(total_records);

          if (n_missing64 > capacity) {
            if (verbose | debug) {
              Rcout << "!!!CPP parser warning: implied imputation exceeds remaining capacity"
                    << ", n_missing:" << n_missing64
                    << " payload_start:" << payload_start
                    << " expected_payload_start:" << expected_payload_start
                    << " payload_timediff:" << payload_timediff
                    << " sample_rate:" << sample_rate
                    << " capacity:" << capacity << "\n";
            }
            Rf_warning("!!!CPP parser warning: implied imputation exceeds remaining capacity, skipping");
          } else {
            int n_missing = static_cast<int>(n_missing64);
            Missingness.set(patch::to_string(expected_payload_start), n_missing);

            if(impute_zeroes && !use_batching) {
              ImputeZeroes(activity_ptr, timeStamps_ptr, nrow, total_records, n_missing, sample_rate, start_time, expected_payload_start, debug);
              total_records += n_missing;
            }
          }
        }

        if(sample_size + total_records > max_samples) {
          Rcout << "sample_size: " << sample_size << " total_records:" << total_records << "\n";
          Rcout << "max_samples: " << max_samples << "\n";
          Rcout << "CPP parser warning: max_samples reached prematurely - breaking\n";
          break;
        }
        expected_payload_start = payload_start + 1;

        if(sample_size == 0 && total_records < max_samples) {
          if (verbose | debug) {
            Rcout << "Activity with Sample Size of 0" << "\n";
            Rcout << "payload start: " << patch::to_string(payload_start) << "\n";
            Rcout << "total_records: " << total_records << "\n";
            Rcout << "max_samples: " << max_samples << "\n";
          }
          Missingness.set(patch::to_string(payload_start), sample_rate);
          if(impute_zeroes && !use_batching) {
            ImputeZeroes(activity_ptr, timeStamps_ptr, nrow, total_records, sample_rate, sample_rate, start_time, payload_start, debug);
            total_records += sample_rate;
          }
        }

        if (sample_size > 0) {

          ++batch_counter;
          if (!use_batching || batch_counter >= batch_begin) {

            // A payload timestamp before start_time, or further past it than
            // the whole recording could possibly run, means the record's
            // timestamp is corrupt. Note the rows it is about to fill.
            {
              int64_t offset_sec =
                static_cast<int64_t>(payload_start) - static_cast<int64_t>(start_time);
              int64_t max_offset = sample_rate > 0
                ? static_cast<int64_t>(max_samples) / static_cast<int64_t>(sample_rate)
                : static_cast<int64_t>(max_samples);
              if (offset_sec < 0 || offset_sec > max_offset) {
                bad_row_start.push_back(total_records + 1); // 1-based, for R
                bad_n_samples.push_back(sample_size);
                bad_payload_start.push_back(static_cast<double>(payload_start));
                bad_offset_sec.push_back(static_cast<double>(offset_sec));
              }
            }

            const TimeBase tb(payload_start, sample_rate, start_time);

            if (type == RECORDTYPE_ACTIVITY) {
              if ( debug & !have_activity) {
                Rcout << "First ACTIVTY packet, sample size: " << sample_size << "\n";
                Rcout << "ACTIVTY packet size: " << size << "\n";
              }

              have_activity = true;
              num_activity = num_activity + 1;
              // bytes2samplesize() derives sample_size from size, and the cap
              // at sample_rate only lowers it, so the packing never needs more
              // than the `size` bytes just made available.
              consumed = ParseActivity(payload, activity_ptr, timeStamps_ptr, nrow,
                                       total_records, sample_size, tb,
                                       scale_factor, digit_multiplier);
              total_records += sample_size;
            } else if (type == RECORDTYPE_ACTIVITY2) {
              if ( debug & !have_activity2) {
                Rcout << "First ACTIVTY2 packet, sample size: " << sample_size << "\n";
              }

              have_activity2 = true;
              num_activity2 = num_activity2 + 1;
              consumed = ParseActivity2(payload, activity_ptr, timeStamps_ptr, nrow,
                                        total_records, sample_size, tb,
                                        scale_factor, digit_multiplier);
              total_records += sample_size;
            }
          } else {
            consumed = size;
          }

        }
      } else {
        consumed = size;
      }

      if (consumed > payload_avail) consumed = payload_avail;
      reader.consume(consumed);

      // checksum byte
      const unsigned char* chk = reader.window(1, &got);
      if (chk == NULL || got < 1) {
        break;
      }
      reader.consume(1);


    } else if (std::ios::cur > 1) {
      Rcout << "CPP parser warning: Stream nro: " << std::ios::cur << ". First item: " << item << " was not a record separator\n";
    }
  }

  if (verbose)
    Rcout << "Total Records: " << total_records << "\n";
  reader.close();

  if(!impute_zeroes || use_batching) {
    if(verbose)
      Rcout << "Removing excess rows \n";
    activityMatrix =  activityMatrix(Range(0, total_records - 1), Range(0, N_ACTIVITYCOLUMNS - 1));
    timeStamps = timeStamps[Range(0, total_records - 1)];
    // sum() over an IntegerVector returns int. With the 100-day fallback at
    // 100 Hz max_samples is 864,000,000, and with impute_zeroes off
    // total_records does not grow, so a handful of anomalous records can push
    // this sum past INT_MAX. Accumulate in 64-bit.
    int64_t missing_total = Missingness.total();
    if(verbose)
      Rcout << "Sum of missingness is: " << missing_total << "\n";
    int64_t n_missing64 =
      static_cast<int64_t>(max_samples) -
      (static_cast<int64_t>(total_records) + missing_total);
    int n_missing = n_missing64 < 0 ? -1 : static_cast<int>(n_missing64);
    if (n_missing < 0) {
      if (verbose | debug) {
        Rcout << "!!!n_missing values less than zero, skipping" << "\n";
      }
      Rf_warning("!!!n_missing values less than zero, skipping");
    } else {
      if(verbose | debug)
        Rcout << "Finding missingness amount: " << n_missing << "\n";
      Missingness.set(patch::to_string(expected_payload_start), n_missing);
    }

  } else {
    int n_missing = max_samples - total_records;
    if (n_missing < 0) {
      if (verbose | debug) {
        Rcout << "!!!total_records > max_samples, nmissing < 0!" << "\n";
      }
      Rf_warning("!!!total_records > max_samples, nmissing < 0!");
    } else {
      Missingness.set(patch::to_string(expected_payload_start), n_missing);
      ImputeZeroes(activity_ptr, timeStamps_ptr, nrow, total_records, n_missing, sample_rate, start_time, expected_payload_start, debug);
    }
  }

  if(verbose)
    Rcout << "Creating dimnames \n";

  colnames(activityMatrix) = CharacterVector::create("X", "Y", "Z");
  if (num_activity <= 1 && num_activity2 > 1) {
    have_activity = false;
    have_activity2 = true;
  }
  if (num_activity2 <= 1 && num_activity > 1) {
    have_activity2 = false;
    have_activity = true;
  }
  if ( have_activity && have_activity2 ) {
    Rcout << "CPP parser warning: ACTIVITY and ACTIVITY2 Packets found!\n";
    Rcout << "Please report file to https://github.com/THLfi/read.gt3x/issues\n";
    Rcout << "num_activity: " << num_activity << " num_activity2:" << num_activity2 << "\n";
  }

  if ( have_activity && !have_activity2 ) {
    colnames(activityMatrix) = CharacterVector::create("Y", "X", "Z");
  }
  activityMatrix.attr("time_index") = timeStamps;
  activityMatrix.attr("missingness") = Missingness.toVector();
  activityMatrix.attr("total_records") = total_records;

  activityMatrix.attr("start_time_param") = param_start_time;
  activityMatrix.attr("features") = features;
  activityMatrix.attr("start_time_info") = start_time;
  activityMatrix.attr("sample_rate") = sample_rate;
  activityMatrix.attr("impute_zeroes") = impute_zeroes;
  activityMatrix.attr("bad_time_records") = DataFrame::create(
    _["row_start"] = wrap(bad_row_start),
    _["n_samples"] = wrap(bad_n_samples),
    _["payload_start"] = wrap(bad_payload_start),
    _["offset_seconds"] = wrap(bad_offset_sec),
    _["stringsAsFactors"] = false);


  if(verbose)
    Rcout << "CPP returning \n";

  return activityMatrix;

}


//' Parse activity samples from a NHANES-GT3X file
//'
//' @param filename path to a activity.bin file inside the unzipped gt3x
//' folder, which contains the activity samples
//' @param max_samples Maximum number of rows to parse.
//' The returned matrix will always contain this number of rows, having zeroes if
//' not data is found.
//' @param scale_factor Scale factor for the activity samples.
//' @param sample_rate sampling rate for activity samples.
//' @param verbose Print the parameters from the activity.bin file and other messages?
//' @param debug Print information for every activity second
//' @param digits Number of significant digits to round the activity samples to.
//'
//' @return
//' Returns a matrix with max_samples rows and 3 columns, where the first 3
//' columns are the acceleration samples and
//' the last column is timestamps in seconds (including hundredth of seconds)
//' starting from 00:00:00 1970-01-01 UTC (UNIX time)
//'
// [[Rcpp::export]]
NumericMatrix parseActivityBin(const char* filename,
                               const int max_samples,
                               const double scale_factor,
                               const int sample_rate,
                               const bool verbose = false,
                               const bool debug = false,
                               const int digits = 3) {
  ByteStream reader(filename);
  // Kept zero-filled: this format has no record structure to bound a short
  // file, so trailing rows past the end of the data must read as zero.
  NumericMatrix activityMatrix(max_samples, N_ACTIVITYCOLUMNS);
  NumericVector timeStamps(max_samples);
  double* activity_ptr = REAL(activityMatrix);
  double* timeStamps_ptr = REAL(timeStamps);
  const R_xlen_t nrow = max_samples;
  const double digit_multiplier = pow(10, digits);

  uint32_t payload_start = 0;
  uint32_t start_time = 0;
  int sample_size = max_samples;

  // activity.bin is one unbroken run of 12-bit triplets. Two samples occupy
  // exactly 9 bytes and leave the nibble cursor back on a byte boundary, so
  // decoding in blocks of an even number of samples is equivalent to decoding
  // the file in one go, without holding all of it in memory at once.
  const int BLOCK_SAMPLES = 16384;
  const TimeBase tb(payload_start, sample_rate, start_time);
  std::vector<unsigned char> block;
  int done = 0;

  while (done < sample_size) {
    int want = sample_size - done;
    if (want > BLOCK_SAMPLES) want = BLOCK_SAMPLES;
    size_t need = activityBytesNeeded(want);

    size_t got;
    const unsigned char* payload = reader.window(need, &got);
    if (payload == NULL) break;
    if (got < need) {
      block.assign(need, 0);
      std::memcpy(block.data(), payload, got);
      payload = block.data();
    }

    // `done` is both the row to start writing at and the sample index the
    // timestamps continue from, so they run unbroken across block boundaries.
    size_t consumed = ParseActivity(payload, activity_ptr, timeStamps_ptr, nrow,
                                    done, want, tb,
                                    scale_factor, digit_multiplier, done);

    reader.consume(consumed < got ? consumed : got);
    done += want;
    if (got < need) break;
  }

  if (verbose)
    Rcout << "Sample size: " << sample_size << "\n";
  reader.close();

  // Changed as indicated that it's Y, X, Z as in :
  // https://github.com/actigraph/NHANES-GT3X-File-Format/blob/master/fileformats/activity.bin.md
  colnames(activityMatrix) = CharacterVector::create("Y", "X", "Z");
  activityMatrix.attr("time_index") = timeStamps[Range(0, sample_size - 1)];

  activityMatrix.attr("start_time_log") = start_time;
  activityMatrix.attr("sample_rate") = sample_rate;

  return activityMatrix ;
}


// Parse second of activity data (type 2) and insert into matrix 'out'
// ref: https://github.com/actigraph/NHANES-GT3X-File-Format/blob/master/fileformats/lux.bin.md
void ParseLux(ByteStream& reader, NumericVector& luxvec, double LuxScaleFactor, double LuxMaxValue,  int sample_size) {

  // `lux` used to be read once per sample straight from the stream, and left
  // holding its previous value when the read failed -- so a lux.bin shorter
  // than sample_size repeated its last reading to the end of the vector, and
  // an empty one read an uninitialised variable. Stopping at end of file
  // leaves the remaining entries at the zero they were allocated with.
  uint16_t lux = 0;
  double dbl_lux;

  for(int i = 0; i < sample_size; ++i) {
    size_t got;
    const unsigned char* p = reader.window(sizeof(uint16_t), &got);
    if (p == NULL || got < sizeof(uint16_t)) break;
    std::memcpy(&lux, p, sizeof(uint16_t));
    reader.consume(sizeof(uint16_t));

    if (lux < 20.0)
      dbl_lux = 0.0;
    else if (lux >= 65535.0)
      dbl_lux = 0.0 ;
    else
      dbl_lux = min(lux * LuxScaleFactor, LuxMaxValue);

    //round to nearest integer
    dbl_lux = round(dbl_lux);
    luxvec(i) = dbl_lux;
  }

}


//' Parse activity samples from a GT3X file
//'
//' @param filename (char*) path to a log.bin file inside the unzipped gt3x folder, which contains the activity samples
//' @param max_samples Maximum number of rows to parse. The returned matrix will always contain this number of rows, having zeroes if
//' not data is found.
//' @param scale_factor Scale factor for the activity samples.
//' @param max_value Maximum value to truncate
//' @param verbose Print the parameters from the log.bin file and other messages?
//'
//' @return
//' Returns a vector with max_samples elements
//'
// [[Rcpp::export]]
NumericVector parseLuxBin(const char* filename,
                          const int max_samples,
                          const double scale_factor,
                          const double max_value,
                          const bool verbose = false) {
  ByteStream reader(filename);
  NumericVector luxvec(max_samples);

  int sample_size = max_samples;

  ParseLux(reader, luxvec, scale_factor, max_value, sample_size);
  if (verbose)
    Rcout << "Lux Sample size: " << sample_size << "\n";
  reader.close();

  return luxvec ;
}
