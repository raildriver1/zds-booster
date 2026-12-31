<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/screenshots/cover-rain.jpg">
  <img src="docs/screenshots/cover-winter.jpg" width="100%" alt="ZDS-Booster 1.3 — превью обновления с рельсовым автобусом РА-3">
</picture>

<p align="center">
  <a href="https://github.com/raildriver1/zds-booster/releases"><strong>Релизы</strong></a> &nbsp;·&nbsp;
  <a href="#установка">Установка</a> &nbsp;·&nbsp;
  <a href="#управление">Управление</a> &nbsp;·&nbsp;
  <a href="#gizmo">Gizmo</a> &nbsp;·&nbsp;
  <a href="docs/guide.md">Сборка и настройка</a>
</p>

**ZDS-Booster** — модификация [ZDSimulator](https://zdsimulator.com/) **55.008** для Windows. Она добавляет рельсовый автобус РА‑3, свободную камеру, редактор приборов и управление погодой во время поездки. Меню открывается по <kbd>F12</kbd>.

## В поездке

<table>
  <tr>
    <td width="50%" valign="top">
      <a href="docs/screenshots/ra3-cab.jpg"><img src="docs/screenshots/ra3-cab.jpg" alt="Вид из кабины РА-3 на перегоне, включены МФДУ и БЛОК"></a>
      <br><strong>РА‑3 · Кабина</strong><br>
      Запустите дизели с пульта. Скорость и давление видны на МФДУ.
    </td>
    <td width="50%" valign="top">
      <a href="docs/screenshots/ra3-saloon.jpg"><img src="docs/screenshots/ra3-saloon.jpg" alt="Кресла и проход к тамбуру в пассажирском салоне РА-3"></a>
      <br><strong>РА‑3 · Салон</strong><br>
      Загляните в вагоны со свободной камерой или передайте объявление из кабины.
    </td>
  </tr>
  <tr>
    <td width="50%" valign="top">
      <a href="docs/screenshots/winter-platform.jpg"><img src="docs/screenshots/winter-platform.jpg" alt="РА-3 у заснеженной платформы под облачным небом"></a>
      <br><strong>У платформы</strong><br>
      Отключите привязку камеры к локомотиву и снимите проход поезда с платформы.
    </td>
    <td width="50%" valign="top">
      <a href="docs/screenshots/rain-cab.jpg"><img src="docs/screenshots/rain-cab.jpg" alt="Дворники и свет прожектора в сумерках, вид из кабины"></a>
      <br><strong>Дождь в сумерках</strong><br>
      Щётки очищают стекло. В луче прожектора РА‑3 видны капли дождя и снежинки.
    </td>
  </tr>
</table>

## Установка

На обложке — превью **1.3**. Здесь описана ветка `main`. В [более ранних релизах](https://github.com/raildriver1/zds-booster/releases) часть функций может отсутствовать.

1. Закройте симулятор и сохраните копию исходной `DGLEngine.dll` и остальных файлов, которые будете заменять.
2. Распакуйте готовую сборку в папку с `ZDSimulator.exe`, сохранив структуру каталогов. Если скачали **Code → Download ZIP**, [соберите DLL и лаунчер из исходников](docs/guide.md#сборка).
3. Для РА‑3 установите [файлы модели и лаунчер](docs/guide.md#установка). Проверьте, что в `locos.ini` есть отдельная строка `RA-3`. Запустите `RA3Launcher.exe` и выберите `RA-3` и номер `01801`.
4. Начните поездку и нажмите <kbd>F12</kbd>. Настройки меню сохраняются в `zdbooster.cfg`.

[Небо маршрута](docs/guide.md#небо-маршрута) · [Подключение RailDriver+](docs/guide.md#внешние-приборы)

## Управление

| Действие | Клавиши |
| :--- | :--- |
| Открыть или закрыть меню бустера | <kbd>F12</kbd> |
| Переключиться между свободной и штатной камерой | <kbd>Alt</kbd> + <kbd>X</kbd> |
| Переключить режим «Без привязки к локомотиву» | <kbd>Alt</kbd> + <kbd>Shift</kbd> + <kbd>X</kbd> |
| Перемещаться | <kbd>W</kbd> <kbd>A</kbd> <kbd>S</kbd> <kbd>D</kbd> или стрелки по выбору |
| Осматриваться | Мышь |
| Подняться или опуститься в полёте | <kbd>Пробел</kbd> / <kbd>Ctrl</kbd> |
| Двигаться быстрее | Удерживайте <kbd>Shift</kbd> |

### Что настроить в F12

- **WORLD → Осадки** — дождь, снег, туман и температура. Для сброса нажмите «Убрать осадки».
- **WORLD → Новая логика неба** — смена панорам в течение суток. В режиме «Мега реализм» время рассвета и заката зависит от выбранного города и даты.
- **RENDER → Небо и освещение** — положение Солнца, тени, облачность, фазы Луны, лунный свет и цветовая температура.
- **RENDER → Графич. эффекты** — отдельные переключатели для FXAA, свечения, резкости, SSAO и других эффектов. По умолчанию эффекты выключены.
- **LOCOMOTIVE → Станция на табло** — выберите название из списка станций маршрута РА‑3.
- **LOCOMOTIVE → Микрофон RA-3** — выберите устройство и удерживайте кнопку «Микрофон» на пульте, пока говорите.

На совместимых БИЛ‑В и БИЛ‑УТ, а также на РА‑3 доступна **АЛС‑ЕН**. [Как выбрать таблицу и проверить индикацию](docs/guide.md#алс-ен).

## Gizmo

В кабине ЧС4Т‑544 мы собрали экран ЭОР из текстовых виджетов. Каждая строка может содержать и подпись, и показания прибора.

<table>
  <tr>
    <td width="50%" valign="top">
      <a href="docs/screenshots/gizmo-position.jpg"><img src="docs/screenshots/gizmo-position.jpg" alt="Выравнивание показания Рур по осям Gizmo"></a>
      <br><strong>Размещение строки</strong>
    </td>
    <td width="50%" valign="top">
      <a href="docs/screenshots/gizmo-display.jpg"><img src="docs/screenshots/gizmo-display.jpg" alt="ЭОР в ЧС4Т-544 с временем, скоростью, станцией и давлением Рур и Ртм"></a>
      <br><strong>Готовый прибор</strong>
    </td>
  </tr>
</table>

1. Откройте <kbd>F12</kbd> → **LOCOMOTIVE → Gizmo режим**.
2. Нажмите **«+ Текст»**, выберите источник **Свой текст** и введите `Рур={UR}` в поле «Имя / текст». Для второй строки используйте `Ртм={TM}`. Значения давления обновляются во время поездки.
3. Подгоните положение, поворот и размер текста под экран. Удерживайте <kbd>Ctrl</kbd> для точной подстройки или <kbd>Shift</kbd> для перемещения с шагом. Нажмите **Готово**.

[Все переменные Gizmo и файлы настроек](docs/guide.md#виджеты-gizmo)

## Поддержка

[Сообщить об ошибке](https://github.com/raildriver1/zds-booster/issues/new) · [Сообщество RailDriver](https://vk.com/raildriver) · [Поддержать проект](donate.txt)

Укажите версии симулятора и бустера, маршрут, локомотив и его номер. Опишите, как повторить ошибку, приложите скриншот и нужный фрагмент `DGLEngine_Log.txt`. Перед публикацией уберите из лога личные данные.

---

Основа проекта — [DGLEngine](https://github.com/maisvendoo/DGLEngine). Лицензия [GPL‑2.0](LICENSE) · [Текст на русском](LICENSE-Russian).
