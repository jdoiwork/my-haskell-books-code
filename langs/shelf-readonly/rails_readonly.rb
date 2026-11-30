# A read-only window, the Rails way: the routes name only index and show,
# and the JSON names only the fields that may go out (as_json(only:)).
# For comparing with tsundoku's ShareRoutes and SharedWork.
# Rails のやり方で、読むだけの窓口：道は index と show だけを挙げ、JSON は
# 外に出してよいフィールドだけを挙げる（as_json(only:)）。
# tsundoku の ShareRoutes・SharedWork とくらべるため
require "action_controller"
require "action_dispatch"
require "active_record"
require "rack/mock"

ActiveRecord::Base.establish_connection(adapter: "sqlite3",
                                        database: ":memory:")
ActiveRecord::Migration.verbose = false
ActiveRecord::Schema.define do
  create_table :works do |t|
    t.string :title, null: false
    t.string :creator, null: false
    t.integer :rating
    t.string :bought_at   # どこで買った：外には出さない
  end
end

class Work < ActiveRecord::Base; end

# ANCHOR: routes
# Ruby on Rails (only index and show: no route can write)
# Ruby on Rails（index と show だけ：書ける道はない）
ROUTES = ActionDispatch::Routing::RouteSet.new
ROUTES.draw do
  resources :works, only: %i[index show]
end
# ANCHOR_END: routes

# ANCHOR: controller
# Ruby on Rails (only the fields that may go out)
# Ruby on Rails（外に出してよいフィールドだけ）
class WorksController < ActionController::API
  SHOWN = %i[title creator rating].freeze

  def index
    render json: Work.all.map { |w| w.as_json(only: SHOWN) }
  end

  def show
    render json: Work.find(params[:id]).as_json(only: SHOWN)
  end
end
# ANCHOR_END: controller

Work.create!(title: "はじめてのドラゴン学", creator: "ギルド図書室",
             rating: 90, bought_at: "古本市")

def ask(method, path)
  Rack::MockRequest.new(ROUTES).request(method, path)
end

shown = ask("GET", "/works/1")
raise shown.body unless shown.status == 200
raise "a field went out" if shown.body.include?("古本市")
raise "no title" unless shown.body.include?("はじめてのドラゴン学")

# A method with no route: the routes say there is none (404).
# 道のないメソッド：道の表は「そんな道はない」と言う（404）
%w[POST PUT PATCH DELETE].each do |method|
  answer = ask(method, "/works/1")
  raise "#{method} was answered #{answer.status}" unless answer.status == 404
end
puts "rails: only GET, and only the fields named"
