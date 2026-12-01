# encoding: utf-8
require "logstash/devutils/rspec/spec_helper"
require "logstash/filters/ip2region"

describe LogStash::Filters::Ip2region do
  fixtures_dir = File.expand_path("../../../../data/fixtures", __dir__)
  v4_database = File.join(fixtures_dir, "ip2region_v4.xdb")
  v6_database = File.join(fixtures_dir, "ip2region_v6.xdb")

  v4_ip = "1.2.3.4"
  v6_ip = "240e:3b7:3272:d8d0:db09:c067:8d59:539e"
  v4_fields = { "country" => "Australia", "province" => "Queensland", "city" => "Brisbane", "country_code" => "AU" }
  v6_fields = { "country" => "中国", "province" => "广东省", "city" => "深圳市", "isp" => "电信", "country_code" => "CN" }

  describe "with both xdb files" do
    config <<-CONFIG
      filter {
        ip2region {
          source => "ip"
          v4_database => "#{v4_database}"
          v6_database => "#{v6_database}"
          add_tag => ["located"]
        }
      }
    CONFIG

    sample({ "ip" => v4_ip }) do
      expect(subject.get("ip2region")).to eq(v4_fields)
      expect(subject.get("tags")).to eq(["located"])
    end

    sample({ "ip" => v6_ip }) do
      expect(subject.get("ip2region")).to eq(v6_fields)
    end

    sample({ "ip" => "::ffff:#{v4_ip}" }) do
      expect(subject.get("ip2region")).to eq(v4_fields)
    end

    ["not-an-ip", "localhost", "1.2.3", "1.2.3.4/24", ""].each do |value|
      sample({ "ip" => value }) do
        expect(subject.get("ip2region")).to be_nil
        expect(subject.get("tags")).to eq(["_ip2region_lookup_failure"])
      end
    end

    sample({ "message" => "no address" }) do
      expect(subject.get("ip2region")).to be_nil
      expect(subject.get("tags")).to be_nil
    end
  end

  ["file", "vectorIndex", "content"].each do |cache_policy|
    describe "with the #{cache_policy} cache policy" do
      config <<-CONFIG
        filter {
          ip2region {
            source => "ip"
            v4_database => "#{v4_database}"
            v6_database => "#{v6_database}"
            v4_cache_policy => "#{cache_policy}"
            v6_cache_policy => "#{cache_policy}"
          }
        }
      CONFIG

      sample({ "ip" => v4_ip }) do
        expect(subject.get("ip2region")).to eq(v4_fields)
      end

      sample({ "ip" => v6_ip }) do
        expect(subject.get("ip2region")).to eq(v6_fields)
      end
    end
  end

  describe "with a custom target, fields and failure tag" do
    config <<-CONFIG
      filter {
        ip2region {
          source => "[client][ip]"
          target => "[client][geo]"
          v4_database => "#{v4_database}"
          fields => ["country_name", "region_name"]
          tag_on_failure => ["_no_region"]
        }
      }
    CONFIG

    sample({ "client" => { "ip" => v4_ip } }) do
      expect(subject.get("[client][geo]")).to eq("country_name" => "Australia", "region_name" => "Queensland")
    end

    sample({ "client" => { "ip" => v6_ip } }) do
      expect(subject.get("[client][geo]")).to be_nil
      expect(subject.get("tags")).to eq(["_no_region"])
    end
  end

  describe "without any xdb file" do
    it "refuses to register" do
      filter = described_class.new("source" => "ip")
      expect { filter.register }.to raise_error(LogStash::ConfigurationError, /v4_database/)
    end
  end

  describe "with an xdb file of the wrong IP version" do
    it "refuses to register" do
      filter = described_class.new("source" => "ip", "v4_database" => v6_database)
      expect { filter.register }.to raise_error(/ip verison not match/)
    end
  end
end
