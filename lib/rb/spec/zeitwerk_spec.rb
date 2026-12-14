# frozen_string_literal: true
#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.

$LOAD_PATH.unshift(File.expand_path("../ext", __dir__))
require "thrift"
require "zeitwerk"

describe "rb:zeitwerk" do
  before(:context) do
    @loader = Zeitwerk::Loader.new
    @loader.push_dir(File.join(__dir__, "gen-rb/zeitwerk"))
    @loader.enable_reloading
    @loader.setup
  end

  before { @loader.reload }

  it "leaves both sides of the Item/Order cycle available for first reference" do
    expect(Shop::Api.autoload?(:Item)).not_to be_nil
    expect(Shop::Api.autoload?(:Order)).not_to be_nil
  end

  %w[
    Shop::Api::Item Shop::Api::Order Shop::Api::Choice Shop::Api::NotFound Shop::Api::Color
    Shop::Api::Set Shop::Api::Catalog Shop::Api::FEATURED Shop::Api::LIMIT
    Shop::Base::HTTPRequest Shop::Base::BaseService
    Thrift::Test::Xtruct2
  ].each do |name|
    it "autoloads #{name} as the first reference" do
      expect { Object.const_get(name) }.not_to raise_error
    end
  end

  it "eager-loads all generated files as Rails zeitwerk:check does" do
    expect { Zeitwerk::Loader.eager_load_all }.not_to raise_error
  end

  it "uses Ruby's Set for enum values and defaults even with a struct named Set" do
    expect(Shop::Api::Color::VALID_VALUES).to eq(::Set[1, 2])
    expect(Shop::Api::Item.new.tags).to eq(::Set[1, 3])
  end

  it "resolves self-references, unions and exceptions" do
    expect(Shop::Api::Item::FIELDS[3][:class]).to equal(Shop::Api::Item)
    expect(Shop::Api::NotFound::FIELDS[1][:class]).to equal(Shop::Api::Choice)
    expect(Shop::Api::Choice::FIELDS[1][:class]).to equal(Shop::Api::Item)
  end

  context "after reloading" do
    before do
      @loader.eager_load
      @previous = [
        Shop::Api::Item, Shop::Api::Order, Shop::Base::HTTPRequest, Thrift::Test::Xtruct,
        Shop::Base::BaseService::Client, Shop::Api::Catalog::Client,
      ]
      @featured = Shop::Api::FEATURED
      @loader.reload
      @loader.eager_load
    end

    it "replaces the generated classes" do
      @previous.each { |klass| expect(Object.const_get(klass.name)).not_to equal(klass) }
    end

    it "rebuilds field references and defaults" do
      expect(Thrift::Test::Xtruct2::FIELDS[2][:class]).to equal(Thrift::Test::Xtruct)
      expect(Shop::Api::Item::FIELDS[2][:class]).to equal(Shop::Api::Order)
      expect(Shop::Api::Order::FIELDS[1][:element][:class]).to equal(Shop::Api::Item)
      expect(Shop::Api::Order.new.request).to be_an_instance_of(Shop::Base::HTTPRequest)
    end

    it "recreates constants from both IDLs in the shared namespace" do
      expect(Shop::Api::FEATURED).not_to equal(@featured)
      expect(Shop::Api::FEATURED).to be_an_instance_of(Shop::Api::FeaturedItem)
      expect(Shop::Api::FEATURED.id).to eq(7)
      expect(Shop::Api::LIMIT).to eq(42)
    end

    it "inherits from the reloaded service" do
      expect(Shop::Api::Catalog::Client.superclass).to equal(Shop::Base::BaseService::Client)
      expect(Shop::Api::Catalog::Processor.superclass).to equal(Shop::Base::BaseService::Processor)
    end
  end

  it "round-trips an order" do
    order = Shop::Api::Order.new(items: [Shop::Api::Item.new(id: 42)])
    bytes = Thrift::Serializer.new.serialize(order)
    expect(Thrift::Deserializer.new.deserialize(Shop::Api::Order.new, bytes)).to eq(order)
  end
end
