require 'minitest/autorun'
require 'rack/mock'
require 'tempfile'
require_relative '../ruby/roda/app'

class RodaUploadCleanupTest < Minitest::Test
  def file_part(name, contents)
    "--boundary\r\nContent-Disposition: form-data; name=\"#{name}\"; filename=\"test.txt\"\r\n" \
      "Content-Type: text/plain\r\n\r\n#{contents}\r\n"
  end

  def request(body, status, expected_files)
    files = []
    paths = []
    env = Rack::MockRequest.env_for(
      '/upload',
      method: 'POST',
      input: body,
      'CONTENT_TYPE' => 'multipart/form-data; boundary=boundary'
    )
    env['rack.multipart.tempfile_factory'] = lambda do |_filename, _content_type|
      tempfile = Tempfile.new('roda-upload-test')
      files << tempfile
      paths << tempfile.path
      tempfile
    end

    response = App.call(env)
    assert_equal status, response[0]
    assert_equal expected_files, files.length
    assert files.all?(&:closed?)
    assert(paths.none? { |path| File.exist?(path) })
    response
  end

  def test_successful_upload
    response = request("#{file_part('file', 'abc')}--boundary--\r\n", 200, 1)
    assert_equal Digest::SHA256.hexdigest('abc'), JSON.parse(response[2].join)['checksum']
  end

  def test_repeated_uploads_are_cleaned_up
    request("#{file_part('file', 'abc')}#{file_part('file', 'def')}--boundary--\r\n", 400, 2)
  end

  def test_unrelated_file_is_cleaned_up_on_validation_failure
    request("#{file_part('other', 'abc')}--boundary--\r\n", 400, 1)
  end

  def test_partially_parsed_uploads_are_cleaned_up
    request(file_part('file', 'abc') + file_part('other', 'def'), 400, 2)
  end
end
