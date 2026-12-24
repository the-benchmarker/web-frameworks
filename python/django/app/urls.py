from django.urls import path
from . import views

urlpatterns = [
    path('', views.index),
    path('user', views.create_user),
    path('user/<str:id>', views.get_user),
    path('serialization', views.serialize),
    path('deserialization', views.read_json),
    path('upload', views.upload),
]
